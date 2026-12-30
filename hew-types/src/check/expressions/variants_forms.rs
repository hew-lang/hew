//! Checker methods grouped by responsibility: variants forms.
//! Split from `expressions.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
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
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;
use std::collections::VecDeque;

impl Checker {
    /// The type whose `Display` renders a value of `ty`, when it has one. An
    /// open literal stays open: every numeric type renders.
    pub(in crate::check) fn display_impl_type(&mut self, ty: &Ty) -> Option<Ty> {
        let open = self.subst.resolve(ty);
        self.implements_display(&open.materialize_literal_defaults())
            .then_some(open)
    }

    /// `display_impl_type` for a value rendered at `span`.
    pub(super) fn rendered_type(&mut self, ty: &Ty, span: &Span) -> Option<Ty> {
        let mut rendered = None;
        self.prove_at_instances(span, |checker| {
            rendered = checker.display_impl_type(ty);
            rendered.is_some()
        });
        rendered
    }

    fn implements_display(&mut self, resolved: &Ty) -> bool {
        if matches!(resolved, Ty::String) {
            return true;
        }
        if matches!(resolved, Ty::Var(_) | Ty::Error) {
            return false;
        }
        // The compiler renders an `instant` as its nanoseconds: a monotonic
        // timestamp has no wall-clock meaning to show.
        if resolved.is_instant() {
            return true;
        }
        // These compiler carriers have a closed Display ABI selected by their
        // builtin discriminator in HIR/codegen (`hew_*_display`), with the
        // shipped `std.builtins` impl supplying the source-level contract.
        // The carrier representation deliberately stays canonical rather than
        // inheriting a `std.builtins.*` nominal name, so a generic nominal-impl
        // lookup alone cannot prove the implementation.  This is the same
        // typed identity boundary used by f-string lowering, not a leaf-name
        // exception; a user `NodeId` remains `builtin: None` and reaches the
        // ordinary trait lookup below.
        if matches!(
            resolved,
            Ty::Named {
                head: crate::TypeHead::Builtin(
                    crate::BuiltinType::NodeId | crate::BuiltinType::Location
                ),
                ..
            }
        ) {
            return true;
        }
        // Display is the prelude's lang-item trait. A program with no
        // `#[lang_item("display")]` declaration has no Display at all, and
        // f-string interpolation accepts only the cases handled above.
        let Some(display) = self.lang_trait(crate::LangItem::Display) else {
            return false;
        };
        if self.type_implements_trait(resolved, display) {
            return true;
        }
        // R6: a trait object is Display when Display is in its bounds'
        // supertrait closure; HIR renders it through that layout slot.
        if let Ty::TraitObject { traits } = resolved {
            return traits.iter().any(|bound| {
                bound
                    .trait_id
                    .is_some_and(|id| id == display || self.trait_extends(id, display))
            });
        }
        // A type parameter (e.g. `T` in `fn f<T: Display>(x: T)`)
        // carries no registered impl of its own, but the enclosing item's
        // where-clause may declare a `Display` bound that satisfies the
        // obligation abstractly. The concrete `Display` impl is selected per
        // monomorphization by HIR's static trait-dispatch lowering.
        // So does an associated projection whose declared bounds include it.
        let wanted = TraitRef::bare(display);
        let bounds = self.active_bounds_for_type(resolved);
        self.bounds_provide(&bounds, &wanted)
    }

    /// Whether `ty` has a structural rendering: a value `f"{v:?}"` can spell
    /// from its own parts.
    pub(in crate::check) fn renders_structurally(&mut self, ty: &Ty) -> bool {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        self.first_unrendered(&resolved).is_none()
    }

    /// The first part of `ty` that `:?` cannot spell, with the type this
    /// package would give `Display`.
    fn first_unrendered(&mut self, ty: &Ty) -> Option<Unrendered> {
        let mut walk = RenderWalk::default();
        let found = self.unrendered_part(ty, None, &mut walk);
        if found.is_none() {
            self.structurally_rendered.extend(walk.done);
        }
        found
    }

    /// The first part of `ty` that `:?` cannot spell, at any depth, with the
    /// innermost type holding it that this package can give `Display`.
    ///
    /// A part with `Display` renders through it, as rendering selects it at
    /// every depth, so only each part's own head is tested here and its
    /// arguments are left to the walk. A user declaration renders through its
    /// fields and variant payloads at this instance, so a field that cannot
    /// render is reported here rather than when the rendering is lowered. A
    /// type parameter is checked at each instantiation instead (see
    /// [`Self::require_structural_render`]). A pending inference variable
    /// defers; the surrounding inference reports its own error.
    ///
    /// Each declaration instance is walked once per check. One met again on
    /// the current path adds nothing; one finished earlier in this walk adds
    /// nothing either, as any part that cannot render ends the whole walk; and
    /// a walk that finds every part renders remembers its instances. A declaration that reaches itself at ever larger arguments,
    /// such as `P<T>` holding a `P<(T, T)>`, has only its arguments checked
    /// once it has grown [`GROWTH_LIMIT`] times on the path, so the walk ends;
    /// such a type is refused for its growing instantiation anyway.
    fn unrendered_part(
        &mut self,
        ty: &Ty,
        holder: Option<&Ty>,
        walk: &mut RenderWalk,
    ) -> Option<Unrendered> {
        if matches!(ty, Ty::Var(_) | Ty::Error) || self.implements_display(ty) {
            return None;
        }
        let unrendered = |owner: Option<&Ty>| {
            Some(Unrendered {
                part: ty.clone(),
                owner: owner.cloned(),
            })
        };
        let owned = self.package_owns(ty).then_some(ty);
        let holder = owned.or(holder);
        let members: Vec<Ty> = match ty {
            Ty::Tuple(members) => members.clone(),
            Ty::Array(element, _) => vec![(**element).clone()],
            Ty::Named {
                head: crate::TypeHead::Param(_),
                ..
            } => Vec::new(),
            Ty::Named { head, .. } if head.is_actor() => return unrendered(holder),
            Ty::Named {
                head: crate::TypeHead::Builtin(builtin),
                args,
            } => {
                if !builtin.renders_structurally() {
                    return unrendered(holder);
                }
                args.clone()
            }
            Ty::Named {
                head: crate::TypeHead::Nominal(nominal),
                args,
            } => {
                if self.structurally_rendered.contains(ty)
                    || walk.done.contains(ty)
                    || walk.visiting.contains(ty)
                    || self.opaque_type_ids.contains(&nominal.id)
                {
                    return None;
                }
                let def = self.type_defs.get(&nominal.id)?;
                if matches!(def.kind, TypeDefKind::Actor | TypeDefKind::Supervisor) {
                    return unrendered(holder);
                }
                let size = type_size(ty);
                let growth = walk
                    .visiting
                    .iter()
                    .filter(|seen| {
                        matches!(seen, Ty::Named { head: crate::TypeHead::Nominal(other), .. }
                            if other.id == nominal.id)
                            && type_size(seen) < size
                    })
                    .count();
                if growth >= GROWTH_LIMIT {
                    args.clone()
                } else {
                    let params = def.type_params.clone();
                    let declared: Vec<Ty> = def
                        .fields
                        .values()
                        .chain(def.variants.values().flat_map(|variant| match variant {
                            VariantDef::Unit => Vec::new(),
                            VariantDef::Tuple(payload) => payload.iter().collect(),
                            VariantDef::Struct(fields) => fields.iter().map(|(_, ty)| ty).collect(),
                        }))
                        .cloned()
                        .collect();
                    self.structural_render_visits += 1;
                    walk.visiting.push(ty.clone());
                    let found = declared.iter().find_map(|member| {
                        let member = self
                            .instantiate_type_def_member(member, &params, args)
                            .materialize_literal_defaults();
                        self.unrendered_part(&member, holder, walk)
                    });
                    walk.visiting.pop();
                    if found.is_none() {
                        walk.done.insert(ty.clone());
                    }
                    return found;
                }
            }
            Ty::Named { args, .. } => args.clone(),
            leaf if leaf.renders_structurally() => Vec::new(),
            _ => return unrendered(holder),
        };
        members
            .iter()
            .find_map(|member| self.unrendered_part(member, holder, walk))
    }

    /// Whether this package declares `ty`, so it may write `impl Display` for
    /// it.
    fn package_owns(&self, ty: &Ty) -> bool {
        let Ty::Named {
            head: crate::TypeHead::Nominal(nominal),
            ..
        } = ty
        else {
            return false;
        };
        let (Some(owner), Some(site)) = (
            self.defs.module(nominal.id.declaration()),
            self.scope_site(),
        ) else {
            return false;
        };
        self.defs.same_package(owner, site.file)
    }

    /// Verify that `ty` renders under `:?`.
    ///
    /// `f"{v:?}"` reaches here only when `v` has no `Display` impl to defer
    /// to, so this is the structural half of the same admission.
    pub(in crate::check) fn require_structural_render(&mut self, ty: &Ty, span: &Span) {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        self.require_instance_render(&resolved, span);
        if let Some(error) = self.structural_render_error(&resolved, span) {
            self.errors.push(error);
        }
    }

    /// Owe a structural rendering of `ty` at each instantiation, when a type
    /// parameter or a pending inference variable decides its parts.
    pub(in crate::check) fn require_instance_render(&mut self, ty: &Ty, span: &Span) {
        if ty.has_type_parameters() || ty.has_inference_var() {
            self.record_generic_requirement(
                super::super::types::GenericRequirementKind::StructuralRender,
                ty,
                span,
            );
        }
    }

    /// The refusal of `:?` on `ty` at `span`, when a part of it cannot render.
    pub(in crate::check) fn structural_render_error(
        &mut self,
        resolved: &Ty,
        span: &Span,
    ) -> Option<TypeError> {
        let Unrendered { part, owner } = self.first_unrendered(resolved)?;
        let rendered = resolved.user_facing().to_string();
        let inner = if part == *resolved {
            String::new()
        } else {
            format!(" because it holds `{}`", part.user_facing())
        };
        let remedy = owner.map_or_else(
            || {
                "anything else needs a type of your own that holds it and implements `Display`"
                    .to_string()
            },
            |owner| {
                format!(
                    "anything else needs `impl Display for {}`",
                    owner.user_facing()
                )
            },
        );
        Some(TypeError::new(
            TypeErrorKind::BoundsNotSatisfied,
            span.clone(),
            format!(
                "type `{rendered}` has no structural rendering{inner} (`:?` renders \
scalars, strings, tuples, fixed arrays, records, enums, `Vec` and `HashMap`; {remedy})"
            ),
        ))
    }

    /// Verify that `ty` has a `Display` impl reachable by f-string
    /// interpolation lowering.
    pub(in crate::check) fn require_display_impl(&mut self, ty: &Ty, span: &Span) {
        if matches!(self.subst.resolve(ty), Ty::Var(_) | Ty::Error) {
            return;
        }
        if self.display_impl_type(ty).is_some() {
            return;
        }
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if self.report_uncalled_function(TypeErrorKind::BoundsNotSatisfied, span, &resolved, None) {
            return;
        }
        let display_trait = self.lang_items.get(crate::LANG_ITEM_DISPLAY).map_or_else(
            || "Display".to_string(),
            |binding| binding.trait_name.clone(),
        );
        let ty_str = format!("{}", resolved.user_facing());
        let advice = self.printing_advice(&resolved);
        self.report_error_with_suggestions(
            TypeErrorKind::BoundsNotSatisfied,
            span,
            format!("type `{ty_str}` does not implement `{display_trait}`, which `{{...}}` in an f-string needs"),
            vec![advice],
        );
    }

    /// Reject a bare constant binding that is ill-formed for this file: one a
    /// file import published into ANOTHER file's scope, or one published here
    /// by more than one owner. The value environment retains a single flat
    /// slot, so selecting it before this check would admit a name the file
    /// never imported, or silently choose the last registration.
    pub(super) fn report_bare_const_scope_error(&mut self, name: &str, span: &Span) -> bool {
        if name.contains('.') || name.contains("::") {
            return false;
        }
        // A local/parameter in an inner body scope shadows imports normally.
        // Only an outer import-scope binding can be ill-formed here.
        if matches!(self.env.lookup_ref_with_depth(Ident::new(name)), Some((depth, _)) if depth > 0)
        {
            return false;
        }
        if self.current_module.is_none() && self.root_value_bindings.contains(name) {
            return false;
        }
        let published = self.published_bare_const_owners.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        ));
        if published.is_none() {
            // A file import publishes its constants into the importing file
            // only. Reaching the flat env slot from a file that did not write
            // that import is out of scope, exactly as it is for its types.
            if let Some(owners) = self.file_import_const_exports.get(name) {
                let candidates: Vec<String> = owners.iter().cloned().collect();
                // The declaring file's own body is a same-owner self-reference,
                // not a cross-file one: the gate exists for a file that did not
                // write the import, and `helper.hew` never imports itself.
                if candidates.iter().any(|identity| {
                    identity
                        .rsplit_once('.')
                        .is_some_and(|(owner, _)| Some(owner) == self.current_module.as_deref())
                }) {
                    return false;
                }
                let detail = candidates
                    .iter()
                    .filter_map(|identity| identity.rsplit_once('.'))
                    .map(|(owner, _)| format!("`{owner}`"))
                    .collect::<Vec<_>>()
                    .join(", ");
                self.report_error_with_suggestions(
                    TypeErrorKind::UndefinedVariable,
                    span,
                    format!(
                        "constant `{name}` is not in scope; it is declared by file {detail}, \
                         which this file does not import"
                    ),
                    candidates
                        .iter()
                        .map(|candidate| format!("qualify the reference, e.g. `{candidate}`"))
                        .collect(),
                );
                return true;
            }
            return false;
        }
        let Some(owners) = published else {
            return false;
        };
        if owners.len() < 2 {
            return false;
        }
        let candidates: Vec<String> = owners.iter().cloned().collect();
        self.report_error_with_suggestions(
            TypeErrorKind::AmbiguousType,
            span,
            format!(
                "ambiguous constant `{name}`: published by {} imported modules",
                candidates.len()
            ),
            candidates
                .iter()
                .map(|candidate| format!("qualify the reference, e.g. `{candidate}`"))
                .collect(),
        );
        true
    }

    /// Construct an enum nominal from the declaration authority already chosen
    /// by the checker. An exact generated-enum owner retains the catalog's
    /// builtin discriminator; every other source declaration wins over builtin
    /// normalization even when its leaf spelling is `Option` or `Result`.
    pub(in crate::check) fn variant_nominal_ty(
        &self,
        owner: crate::NominalId,
        type_args: Vec<Ty>,
    ) -> Ty {
        let path = self.defs.path(owner.declaration());
        if let Some(builtin) = self.source_authorized_generated_enum_builtin(path) {
            return Ty::named_head(crate::TypeHead::Builtin(builtin), type_args);
        }
        Ty::named_head(self.head_of_declaration(owner), type_args)
    }

    /// A bare variant is an error-recovery candidate only when its enum is
    /// bound in this file. Generated companion types are nested members.
    pub(in crate::check) fn bare_variant_owner(
        &self,
        name: &str,
        accepts: impl Fn(&TypeDef, &VariantDef) -> bool,
    ) -> Option<(crate::NominalId, &TypeDef, Symbol)> {
        let file = self.current_declaration_module()?;
        self.type_defs
            .iter()
            .filter_map(|(id, td)| {
                let variant = td.variants.get(name)?;
                if !accepts(td, variant) {
                    return None;
                }
                let spelling =
                    self.scopes
                        .visible_type_name(file, self.defs.name(id.declaration()), *id)?;
                Some((*id, td, spelling))
            })
            .min_by_key(|(id, _, _)| {
                let module = self
                    .defs
                    .module(id.declaration())
                    .map(|module| self.scopes.namespace_of(module));
                (module != Some(self.scopes.namespace_of(file)), *id)
            })
    }

    /// Report a variant written without the payload its declaration asks for,
    /// or with one it does not have, and show the form to write.
    pub(in crate::check) fn report_variant_form(
        &mut self,
        owner: &str,
        name: &str,
        variant: &VariantDef,
        span: &Span,
    ) {
        let path = format!("{}.{name}", crate::error::source_path(owner));
        let (form, help) = match variant {
            VariantDef::Unit => (
                "takes no arguments".to_owned(),
                format!("write `{path}` on its own"),
            ),
            VariantDef::Tuple(types) => {
                let shown = |ty: &Ty| format!("`{}`", ty.user_facing());
                let help = if let [only] = types.as_slice() {
                    let only = self.subst.resolve(only);
                    // A type the program has not chosen yet says nothing.
                    let unknown = matches!(
                        only,
                        Ty::Named {
                            head: crate::TypeHead::Param(_),
                            ..
                        }
                    ) || only.has_inference_var()
                        || only.contains_error();
                    if unknown {
                        format!("write `{path}(value)`")
                    } else {
                        format!(
                            "write `{path}(value)`, with a value of type {}",
                            shown(&only)
                        )
                    }
                } else {
                    let values: Vec<_> = (1..=types.len()).map(|n| format!("value{n}")).collect();
                    let types: Vec<_> = types.iter().map(shown).collect();
                    format!(
                        "write `{path}({})`, with values of types {}",
                        values.join(", "),
                        types.join(", ")
                    )
                };
                let count = crate::error::count_of(types.len(), "argument");
                (format!("requires {count} in parentheses"), help)
            }
            VariantDef::Struct(fields) => {
                let fields: Vec<_> = fields.iter().map(|(f, _)| format!("{f}: ..")).collect();
                (
                    "requires named fields in braces".to_owned(),
                    format!("write `{path} {{ {} }}`", fields.join(", ")),
                )
            }
        };
        self.report_error_with_suggestions(
            TypeErrorKind::PathKindMismatch,
            span,
            format!("variant `{path}` {form}"),
            vec![help],
        );
    }

    /// Look up an identifier as a unit enum variant or qualified variant name.
    #[allow(
        clippy::too_many_lines,
        reason = "multi-branch variant resolution: unqualified, qualified-in-type_defs, and qualified-in-fn_sigs each need distinct handling"
    )]
    pub(in crate::check) fn resolve_identifier_variant(&mut self, ident: Ident, span: &Span) -> Ty {
        let name = ident.name.as_str();
        // `Machine::State` / `Enum::Variant` is a value expression, so it
        // bypasses the ordinary TypeExpr resolver. Apply the same published
        // bare-type ambiguity gate before a last-writer `type_defs` entry can
        // select one machine/enum owner.
        if let Some((type_prefix, _)) = name.rsplit_once("::") {
            if !type_prefix.contains('.') && self.report_bare_type_scope_error(type_prefix, span) {
                return Ty::Error;
            }
        }
        if let Some((id, td, spelling)) = self.bare_variant_owner(name, |td, variant| {
            matches!(variant, VariantDef::Tuple(_)) || Self::variant_is_source_unit(td, name)
        }) {
            let recovery = if matches!(td.variants.get(name), Some(VariantDef::Tuple(_))) {
                Ty::Error
            } else {
                self.instantiated_unit_variant_ty(id, td)
            };
            self.report_bare_variant_expr(name, &format!("{spelling}.{name}"), span);
            return recovery;
        }
        let mut found = None;
        // Handle qualified variant names (e.g., Light::Off, LightEvent::Toggle)
        if found.is_none() {
            if let Some(pos) = name.rfind("::") {
                let type_prefix = &name[..pos];
                let variant_name = &name[pos + 2..];
                // A bare prelude/import binding may name a source-owned enum
                // whose declaration identity is qualified.  Preserve the
                // exact published owner before constructing the variant result
                // so `LookupError::NotFound` agrees with a `LookupError`
                // annotation that already resolved to `std.lookup_error`.
                let owner = self
                    .nominal_in_scope(Ident::new(type_prefix))
                    .or_else(|| self.nominal_at_path(type_prefix))
                    .or_else(|| {
                        let canonical = self.published_bare_type_qualified(type_prefix)?;
                        self.nominal_at_path(&canonical)
                    });
                if let Some((owner, td)) = owner.and_then(|id| Some((id, self.type_defs.get(&id)?)))
                {
                    if let Some(variant) = td.variants.get(variant_name).cloned() {
                        if Self::variant_is_source_unit(
                            td,
                            name.rsplit("::").next().unwrap_or(name),
                        ) {
                            // Instantiate type params with fresh inference variables
                            // so that `Option::None` in `let x: Option<i64> = Option::None`
                            // unifies correctly with the annotation.  Bare `Named { "Option",
                            // [] }` fails arity unification against `Named { "Option", [I64] }`.
                            //
                            // Guard: only use fn_sig when its return type names the same enum as
                            // type_prefix.  Two enums sharing a bare variant name (e.g. both
                            // declaring `None`) would collide in fn_sigs because the key is the
                            // bare variant name; without the guard, `A::None` could return
                            // `Named { B, [?] }`.
                            let ty = self.instantiated_unit_variant_ty(owner, td);
                            found = Some(ty);
                        } else {
                            self.report_variant_form(type_prefix, variant_name, &variant, span);
                            return Ty::Error;
                        }
                    }
                }
                // Import-alias fallback: `Geo::Unit` where "Geo" is an alias for
                // "shapes.Shape".  Resolve through `import_type_name_aliases` and
                // retry the unit-variant lookup under the canonical qualified name.
                if found.is_none() {
                    if let Some(canonical) = self
                        .import_type_name_aliases
                        .get(&(
                            self.current_module.clone(),
                            self.current_module_idx,
                            type_prefix.to_string(),
                        ))
                        .cloned()
                    {
                        if let Some((owner, td)) = self
                            .nominal_at_path(&canonical)
                            .and_then(|id| Some((id, self.type_defs.get(&id)?)))
                        {
                            if let Some(_variant) = td.variants.get(variant_name) {
                                if Self::variant_is_source_unit(
                                    td,
                                    name.rsplit("::").next().unwrap_or(name),
                                ) {
                                    let ty = self.instantiated_unit_variant_ty(owner, td);
                                    found = Some(ty);
                                }
                            }
                        }
                    }
                }
            }
        }
        if let Some(ty) = found {
            self.record_variant_constructor_plan(
                name.rsplit("::").next().unwrap_or(name),
                &ty,
                &[],
                span,
            );
            ty
        } else {
            // Detect recursive closure self-reference: if we are inside a lambda
            // body (capture depth is set) and the name matches the let-binding
            // being defined, emit ClosureRecursive rather than UndefinedVariable.
            // By-value capture cannot capture a value before construction, so
            // recursive closures are forbidden in v0.5.
            if self.lambda_capture_depth.is_some()
                && self
                    .pending_let_closure_name
                    .as_deref()
                    .is_some_and(|pending| pending == name)
            {
                self.report_error(
                    TypeErrorKind::ClosureRecursive {
                        name: name.to_string(),
                    },
                    span,
                    format!(
                        "closure cannot refer to its own binding \
                         `{name}` — recursive closures require a fixed-point surface that \
                         is not available in this version; use a named function instead"
                    ),
                );
                return Ty::Error;
            }
            if name == "self" {
                // Inside an actor, bare `self` is the actor's own handle:
                // `Self` is the actor type. Actor state is still reached
                // through a field, as `self.count` or bare `count`.
                if let Some(actor_ty) = &self.current_actor_type {
                    return Ty::actor_handle_of(actor_ty);
                }
                self.report_error(
                    TypeErrorKind::UndefinedVariable,
                    span,
                    "`self` is the actor's own handle and exists only inside an actor \
                     body or a method that declares it; add a `self` receiver: \
                     `fn method(self)`"
                        .to_string(),
                );
            } else {
                if self.report_private_file_import(ident, span, visibility::BareUse::Value) {
                    return Ty::Error;
                }
                let closed = self
                    .effect_graph
                    .current_body
                    .clone()
                    .and_then(|body| self.diagnostic_sites.closed_bindings.get(&(body, ident)))
                    .filter(|definition| definition.end <= span.start)
                    .cloned();
                let local_names: Vec<&str> = self.env.all_names().map(Symbol::as_str).collect();
                let similar = crate::error::find_similar(
                    name,
                    local_names
                        .iter()
                        .copied()
                        .chain(self.sigs().entries().map(|(key, _)| key)),
                );
                let message = if self.field_shorthand_values.contains(span) {
                    format!("cannot find `{name}` in scope (field shorthand for `{name}`)")
                } else {
                    format!("undefined variable `{name}`")
                };
                let mut help = Vec::new();
                if matches!(name, "null" | "nil" | "None" | "undefined") {
                    help.push(
                        "Hew has no null value; an absent value is `Option`'s `.None`, \
                         as in `let x: Option<i64> = .None;`"
                            .to_string(),
                    );
                } else if let Some(module) = crate::error::unimported_std_module(name) {
                    help.push(format!(
                        "`{name}` is a standard-library module; import it with `import {module};`"
                    ));
                } else {
                    help = self.unqualified_name_advice(name);
                    if help.is_empty() {
                        help.extend(
                            crate::check::advice::foreign_function_advice(name).map(str::to_string),
                        );
                    }
                }
                self.report_error_with_spelling_suggestions(
                    TypeErrorKind::UndefinedVariable,
                    span,
                    Some(span),
                    message,
                    if help.is_empty() { similar } else { Vec::new() },
                    help,
                );
                if let (Some(definition), Some(error)) = (closed, self.errors.last_mut()) {
                    error.notes.push((
                        definition,
                        format!("this `{name}` belongs to a scope that has ended"),
                        self.current_module.clone(),
                    ));
                }
            }
            Ty::Error
        }
    }

    /// Materialize a unit enum or machine-state constructor from the owning
    /// declaration, not the globally shared variant-name signature.  A
    /// generic `Lifecycle::Created` has no payload from which to infer `T`, so
    /// it must introduce fresh variables that its expected type can unify;
    /// consulting a bare `Created` signature lets an unrelated owner erase
    /// that generic identity.
    fn instantiated_unit_variant_ty(&self, owner: crate::NominalId, td: &TypeDef) -> Ty {
        let args = td
            .type_params
            .iter()
            .map(|_| Ty::Var(TypeVar::fresh()))
            .collect();
        self.variant_nominal_ty(owner, args)
    }

    pub(super) fn record_dyn_index_method_call(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        span: &Span,
    ) -> Option<FnSig> {
        let trait_id = self.lang_trait(crate::LangItem::Index)?;
        let trait_name = self.defs.path(trait_id).to_string();
        let layout_slot = self.dyn_layout_slot_of(traits, trait_id, "at", span)?;
        let bound = &traits[layout_slot.bound];
        let slot = layout_slot.slot;
        let slot_facts = self
            .trait_object_layouts
            .get(traits)?
            .slots
            .get(slot as usize)?;
        let sig = slot_facts.signature.clone();
        let effect = slot_facts.effect;
        let target = crate::check::dispatch::CallTarget::DynamicVtable {
            declaring_trait: layout_slot.declaring_trait,
            method: layout_slot.method,
            slot,
        };
        self.dyn_trait_method_calls.insert(
            SpanKey::in_module(span, self.current_module_idx),
            crate::check::types::DynMethodCall {
                target,
                trait_name: bound.trait_name.clone(),
                method_name: "at".to_string(),
                slot,
                signature: sig.clone(),
                effect,
            },
        );
        self.record_method_call_receiver_kind(
            span,
            crate::check::types::MethodCallReceiverKind::TraitObject { trait_name },
        );
        Some(sig)
    }

    pub(in crate::check) fn context_variant_expected_owner(
        &mut self,
        expected: &Ty,
        span: &Span,
    ) -> Option<String> {
        let resolved = self.subst.resolve(expected);
        // An already-broken expected type has a diagnostic of its own. Naming
        // it again as "found `<error>`" is a cascade, and since v0.6.0 the
        // dotted spelling is the only one users write, so every scrutinee or
        // argument that fails to resolve would carry this second error.
        if matches!(resolved, Ty::Error) {
            return None;
        }
        let Ty::Named { head, .. } = &resolved else {
            self.report_error_with_suggestions(
                TypeErrorKind::ContextVariantNoType,
                span,
                format!(
                    "E_CONTEXT_VARIANT_NO_TYPE: contextual variant requires one expected enum or machine type, found `{}`",
                    resolved.user_facing()
                ),
                self.context_variant_edge_hint(),
            );
            return None;
        };
        let name = head.registry_key();
        let builtin = head.builtin();

        if matches!(builtin, Some(BuiltinType::Option | BuiltinType::Result)) {
            return Some(name.to_string());
        }
        let declaration = head.declaration(&self.defs);
        let Some(definition) = declaration.and_then(|id| self.type_defs.get(&id)) else {
            self.report_error(
                TypeErrorKind::ContextVariantNoType,
                span,
                format!(
                    "E_CONTEXT_VARIANT_NO_TYPE: expected type `{name}` is not an enum or machine"
                ),
            );
            return None;
        };
        if !matches!(definition.kind, TypeDefKind::Enum | TypeDefKind::Machine) {
            self.report_error(
                TypeErrorKind::ContextVariantNoType,
                span,
                format!(
                    "E_CONTEXT_VARIANT_NO_TYPE: expected type `{name}` is not an enum or machine"
                ),
            );
            return None;
        }
        Some(
            self.defs
                .path(declaration.expect("definition has an owner").declaration())
                .to_string(),
        )
    }

    pub(in crate::check) fn context_variant_definition(
        &self,
        expected: &Ty,
        variant: &str,
    ) -> Option<VariantDef> {
        self.ty_type_def(&self.subst.resolve(expected))
            .and_then(|definition| definition.variants.get(variant))
            .cloned()
    }

    pub(in crate::check) fn record_context_variant_resolution(
        &mut self,
        expected: &Ty,
        name: hew_parser::ast::Symbol,
        span: &Span,
    ) {
        let Ty::Named { head, .. } = self.subst.resolve(expected) else {
            return;
        };
        // `Option` and `Result` belong to the compiler and declare no variants.
        if let Some(builtin) = head.builtin().and_then(crate::BuiltinType::generic_enum) {
            let index = builtin
                .variants
                .iter()
                .position(|variant| variant.name == name.as_str());
            if let (Some(index), Some(site)) = (index, self.scope_site()) {
                self.scopes.record_resolution(
                    site,
                    span,
                    super::super::scope::Resolution::Variant(
                        head,
                        u32::try_from(index).expect("builtin variant index fits u32"),
                    ),
                );
            }
            return;
        }
        let Some(owner) = head.declaration(&self.defs) else {
            return;
        };
        let declaration = self
            .defs
            .member_of_kind(owner.declaration(), name, crate::DeclarationKind::Variant)
            .or_else(|| {
                self.defs.member_of_kind(
                    owner.declaration(),
                    name,
                    crate::DeclarationKind::MachineState,
                )
            });
        if let (Some(declaration), Some(site)) = (declaration, self.scope_site()) {
            self.scopes.record_resolution(
                site,
                span,
                super::super::scope::Resolution::of_member(&self.defs, declaration),
            );
        }
    }

    pub(in crate::check) fn require_unsafe(
        &mut self,
        declaration: Option<crate::DefId>,
        name: &str,
        span: &Span,
    ) {
        if !self.in_unsafe
            && declaration.is_some_and(|declaration| self.extern_table.requires_unsafe(declaration))
        {
            self.report_error(
                TypeErrorKind::UnsafeOperationRequiresBlock { operation: "extern fn call".to_string() },
                span,
                format!("using extern function `{name}` requires an `unsafe` block. Check its safety requirements and wrap the use in `unsafe`"),
            );
        }
    }

    /// Resolve a module-qualified value-constructor reference of the form
    /// `module.Type::Variant` to its result type.  Emits a fail-closed
    /// diagnostic for each of the four error shapes (unknown module alias,
    /// no exported type, no such variant, struct-variant without braces)
    /// — never falls through to the leaky "undefined variable" /
    /// "undefined type" surface.  Called only from the
    /// `check_field_access` pre-dispatch arm.
    #[expect(
        clippy::too_many_lines,
        reason = "module-qualified variant references retain import provenance, diagnostics and constructor plans together"
    )]
    pub(in crate::check) fn check_module_qualified_variant_ref(
        &mut self,
        module_short: &str,
        type_name: &str,
        variant_name: &str,
        span: &Span,
    ) -> Ty {
        let lifecycle_surface = format!("{module_short}.{type_name}::{variant_name}");
        let Ok(_) = self.canonicalize_source_lifecycle_value_path(&lifecycle_surface, span) else {
            return Ty::Error;
        };
        if !self.module_binding_in_current_file(Ident::new(module_short)) {
            let similar =
                crate::error::find_similar(module_short, self.modules.iter().map(String::as_str));
            self.report_error_with_suggestions(
                TypeErrorKind::UndefinedVariable,
                span,
                format!("unknown module alias `{module_short}`"),
                similar,
            );
            return Ty::Error;
        }
        self.resolve_import_use(Ident::new(module_short));
        let Some((owner, td)) = self
            .resolve_module_type_declaration(module_short, type_name)
            .and_then(|id| Some((id, self.type_defs.get(&id)?.clone())))
        else {
            let similar = self
                .module_type_exports_for_binding(module_short)
                .map(|set| crate::error::find_similar(type_name, set.iter().map(String::as_str)))
                .unwrap_or_default();
            self.report_error_with_suggestions(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!("module `{module_short}` has no exported type `{type_name}`"),
                similar,
            );
            return Ty::Error;
        };
        let Some(variant) = td.variants.get(variant_name).cloned() else {
            let similar =
                crate::error::find_similar(variant_name, td.variants.keys().map(String::as_str));
            self.report_error_with_suggestions(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!("type `{module_short}.{type_name}` has no variant `{variant_name}`"),
                similar,
            );
            return Ty::Error;
        };
        if Self::variant_is_source_unit(&td, variant_name) {
            let args = td
                .type_params
                .iter()
                .map(|_| Ty::Var(TypeVar::fresh()))
                .collect();
            let result = self.variant_nominal_ty(owner, args);
            self.record_variant_constructor_plan(variant_name, &result, &[], span);
            return result;
        }
        match variant {
            VariantDef::Unit => {
                // Instantiate type params with fresh inference vars so generic
                // enums (e.g. `Option<T>::None`) unify against later annotations.
                // Mirrors the unit-variant path in `resolve_identifier_variant`.
                let args: Vec<Ty> = td
                    .type_params
                    .iter()
                    .map(|_| Ty::Var(TypeVar::fresh()))
                    .collect();
                self.variant_nominal_ty(owner, args)
            }
            VariantDef::Tuple(params) => {
                // Tuple-variant naked reference (no call): treat as a function
                // value, matching the bare-identifier function-value path at
                // expressions.rs (resolve_identifier).  The call form
                // `m.Type::V(args)` is handled by `check_method_call` via
                // `lookup_variant_constructor`.
                let args: Vec<Ty> = td
                    .type_params
                    .iter()
                    .map(|_| Ty::Var(TypeVar::fresh()))
                    .collect();
                let ctor_subst_map: HashMap<crate::ParamHead, Ty> = td
                    .type_params
                    .iter()
                    .zip(args.iter())
                    .map(|(p, a)| (*p, a.clone()))
                    .collect();
                let subst_params: Vec<Ty> = params
                    .iter()
                    .map(|p| p.substitute_type_params_parallel(&ctor_subst_map))
                    .collect();
                let ret = self.variant_nominal_ty(owner, args);
                Ty::Function {
                    capabilities: crate::CallableCapabilities::FUNCTION_ITEM,
                    params: subst_params
                        .into_iter()
                        .map(crate::CallableParameter::borrowed)
                        .collect(),
                    ret: Box::new(ret),
                }
            }
            VariantDef::Struct(_) => {
                // Struct variants require the braced initializer; parse never
                // reaches this arm in the StructInit shape (that goes through
                // `check_struct_init`).  A naked `m.E::V` for a struct variant
                // is a user error — emit a hint rather than silently typing it.
                self.report_error(
                    TypeErrorKind::UndefinedField,
                    span,
                    format!(
                        "variant `{module_short}.{type_name}.{variant_name}` is a struct \
                         variant; use `{module_short}.{type_name}.{variant_name} {{ ... }}` \
                         to construct it"
                    ),
                );
                Ty::Error
            }
        }
    }

    /// The struct variant a resolved constructor path names, read from the
    /// owner the resolver selected. Two declarations that share a leaf
    /// spelling, such as a root `Gate.Opened` and a module's `Gate.Opened`,
    /// never compete here.
    #[expect(
        clippy::type_complexity,
        reason = "exact variant-owner lookup carries the owner, fields, and type parameters together"
    )]
    pub(super) fn resolved_struct_variant_init(
        &self,
        owner: crate::TypeHead,
        path: &hew_parser::ast::Path,
    ) -> Option<(crate::NominalId, Vec<(String, Ty)>, Vec<crate::ParamHead>)> {
        let owner = owner.declaration(&self.defs)?;
        let variant = path.last()?;
        let type_def = self.type_defs.get(&owner)?;
        match type_def.variants.get(variant.name.as_str())? {
            VariantDef::Struct(fields) => {
                Some((owner, fields.clone(), type_def.type_params.clone()))
            }
            _ => None,
        }
    }

    /// The `is` value-form allowance decision over two fully resolved
    /// operands, as the diagnostics it produces (empty when the comparison is
    /// admitted).
    ///
    /// Shared by [`Self::synthesize_is`] and the deferred re-check in
    /// [`Self::report_unresolved_inference_holes`] so an `is` whose operand
    /// types only settle at a call site reaches the identical answer. The two
    /// callers differ only in how a diagnostic is routed to its source module,
    /// which is why this returns them instead of reporting.
    pub(in crate::check) fn is_value_form_diagnostics(
        &self,
        lhs_span: &Span,
        lhs_resolved: &Ty,
        rhs_span: &Span,
        rhs_resolved: &Ty,
        span: &Span,
    ) -> Vec<(TypeErrorKind, Span, String)> {
        let lhs_ok = self.is_identity_capable(lhs_resolved);
        let rhs_ok = self.is_identity_capable(rhs_resolved);
        let mut diagnostics = Vec::new();

        // One rejection per `is` expression when both operands resolve to the
        // same value type: two carets carrying a byte-identical message about
        // one type reads as two separate bugs. Operands of *different* value
        // types still get one diagnostic each, since each names its own type.
        let same_value_type = !lhs_ok && !rhs_ok && lhs_resolved == rhs_resolved;
        if !lhs_ok {
            diagnostics.push(is_value_type_diagnostic(lhs_span, lhs_resolved));
        }
        if !rhs_ok && !same_value_type {
            diagnostics.push(is_value_type_diagnostic(rhs_span, rhs_resolved));
        }

        // Cross-class / cross-instantiation mismatch (e.g. `Vec<int> is Vec<String>`
        // or `<actor handle> is Vec<int>`) — only reported when both sides are
        // independently identity-capable; otherwise the value-type rejection
        // above carries the diagnostic.
        if lhs_ok && rhs_ok && lhs_resolved != rhs_resolved {
            diagnostics.push((
                TypeErrorKind::Mismatch {
                    expected: lhs_resolved.user_facing().to_string(),
                    actual: rhs_resolved.user_facing().to_string(),
                },
                span.clone(),
                format!(
                    "`is` operands must have the same type; found `{}` and `{}`",
                    lhs_resolved.user_facing(),
                    rhs_resolved.user_facing()
                ),
            ));
        }

        diagnostics
    }

    pub(super) fn resolve_is_type_pattern(&self, rhs: &Expr) -> Option<Ty> {
        let Expr::Ident(name) = rhs else {
            return None;
        };
        Ty::from_name(name.name.as_str()).or_else(|| {
            self.nominal_in_scope(*name)
                .map(|id| Ty::named_head(self.head_of_declaration(id), Vec::new()))
        })
    }

    pub(super) fn synthesize_is_type_pattern(
        &mut self,
        lhs: &Spanned<Expr>,
        lhs_ty: &Ty,
        rhs: &Spanned<Expr>,
        rhs_ty: &Ty,
        span: &Span,
    ) -> Ty {
        let lhs_resolved = self.subst.resolve(lhs_ty);
        let rhs_resolved = self.subst.resolve(rhs_ty);

        if matches!(lhs_resolved, Ty::Error | Ty::Var(_))
            || matches!(rhs_resolved, Ty::Error | Ty::Var(_))
        {
            return Ty::Bool;
        }

        let lhs_ok = self.is_identity_capable(&lhs_resolved);
        let rhs_ok = self.is_identity_capable(&rhs_resolved);

        // Same de-duplication as the value form: `a is i64` where `a: i64`
        // names one type, so it gets one diagnostic.
        let same_value_type = !lhs_ok && !rhs_ok && lhs_resolved == rhs_resolved;
        if !lhs_ok {
            self.report_is_value_type(&lhs.1, &lhs_resolved);
        }
        if !rhs_ok && !same_value_type {
            self.report_is_value_type(&rhs.1, &rhs_resolved);
        }

        if lhs_ok && rhs_ok && lhs_resolved != rhs_resolved {
            self.report_error(
                TypeErrorKind::Mismatch {
                    expected: lhs_resolved.user_facing().to_string(),
                    actual: rhs_resolved.user_facing().to_string(),
                },
                span,
                format!(
                    "`is` type pattern must match the operand type; found `{}` and `{}`",
                    lhs_resolved.user_facing(),
                    rhs_resolved.user_facing()
                ),
            );
        } else if lhs_ok && rhs_ok {
            if !matches!(lhs.0, Expr::Ident(_)) {
                self.report_error(
                    TypeErrorKind::CheckerInvariant,
                    &lhs.1,
                    "`is` type pattern reached a non-identifier operand; report this compiler bug"
                        .to_string(),
                );
                return Ty::Bool;
            }
            let rhs_key = SpanKey::in_module(&rhs.1, self.current_module_idx);
            self.is_type_patterns.insert(rhs_key, rhs_resolved.clone());
            self.record_type(&rhs.1, &rhs_resolved);
            // Static-tautology warning: the LHS type already equals the RHS
            // type pattern, so the comparison lowers to `Bool(true)` (see
            // `hew-hir/src/lower/expr.rs` `Expr::Is` arm) and any `else` branch
            // gated on the negation is silently dead. Surface this as a
            // `RedundantIs` warning so the user is told before they wonder
            // why their else-branch never runs.
            self.warnings.push(crate::error::TypeError {
                fixes: Vec::new(),
                severity: crate::error::Severity::Warning,
                kind: TypeErrorKind::RedundantIs,
                span: span.clone(),
                message: format!(
                    "`is {0}` is always true here: the operand already has type `{0}`",
                    rhs_resolved.user_facing()
                ),
                notes: vec![],
                suggestions: vec![
                    "remove the `is` check, or compare against a different type".to_string()
                ],
                source_module: None,
            });
        }

        Ty::Bool
    }

    /// Report `E_IS_VALUE_TYPE` for a value-type operand of `is`.
    pub(super) fn report_is_value_type(&mut self, span: &Span, ty: &Ty) {
        let (kind, span, message) = is_value_type_diagnostic(span, ty);
        self.report_error(kind, &span, message);
    }

    /// Classify a resolved type as identity-bearing: `is` is handle identity
    /// only (HEW-SPEC-2026 §3.4.3's pid handle category).
    ///
    /// Returns `true` when `is` is valid on values of this type:
    ///
    /// * Actors and actor handles: `TypeDefKind::Actor` named types and
    ///   their own actor-handle types.
    ///
    /// Returns `false` for value types: scalars, `String`, `bytes`,
    /// `type Foo { ... }` record declarations (`TypeDefKind::Struct`),
    /// `record` types, `enum` declarations (`TypeDefKind::Enum`), machines
    /// (`TypeDefKind::Machine`), heap-backed collections (`Vec<T>`,
    /// `HashMap<K,V>`, `HashSet<T>`), tuples, arrays, slices, ranges,
    /// durations, functions, closures, and trait objects. Caller is
    /// responsible for handling `Ty::Var` / `Ty::Error` before invoking this
    /// predicate.
    ///
    /// This is the single authority for the `is` allowance set: HIR lowering,
    /// MIR, and the codegen front all read the answer from here and never
    /// re-derive it. The set is exactly the set
    /// of shapes the codegen front can identity-compare, so the
    /// `Instr::IdentityCompare` legality check stays an unreachable backstop
    /// rather than a user-visible diagnostic.
    pub(super) fn is_identity_capable(&self, ty: &Ty) -> bool {
        match ty {
            // Named types: actor handles and any user `TypeDef` whose kind
            // carries heap/reference identity.
            Ty::Named { head, .. } => {
                // Actor handles.
                if ty.as_local_actor_ref().is_some() {
                    return true;
                }
                // Actor declarations are the only identity-bearing user
                // `TypeDef`. Everything else a `TypeDef` can name is a value:
                //
                // * `type Foo { ... }` records (`TypeDefKind::Struct`) are
                //   copy-on-write values with structural `==` and no pointer
                //   identity (`docs/language/ownership.hew`).
                // * `enum` declarations are tagged values. An `indirect` enum
                //   does carry a heap box, but `indirect` is a layout
                //   annotation (HEW-SPEC-2026 §3.7.4) — admitting it to `is`
                //   would promote it to a semantic one and make identity
                //   depend on how a variant happens to be laid out, so every
                //   enum is rejected uniformly.
                // * Machines are tagged state values with payload fields, the
                //   same value class as an enum.
                //
                // None of the three has an `IdentityCompare` representation in
                // the codegen front, which is the other half of the answer:
                // the set here is the set codegen can lower, so its legality
                // check stays an unreachable backstop.
                if let Some(td) = self.head_type_def(*head) {
                    return matches!(td.kind, TypeDefKind::Actor);
                }
                false
            }

            // Everything else is a value type for `is` purposes: scalars,
            // `String`, `bytes`, `Vec`/`HashMap`/`HashSet` (copy-on-write
            // values with structural `==`, HEW-SPEC-2026 §3.4.3's value
            // category), tuples, arrays, slices, function/closure
            // types, pointers, trait objects, durations, unit, never, tasks,
            // type vars (handled by caller), and the error sentinel.
            _ => false,
        }
    }

    /// Return `true` if `ty` is a v0.5 substrate handle type (affine — consumed
    /// by exactly one method call). These are `Duplex<S,R>`, `Sink<T>`,
    /// `Stream<T>`, `SendHalf<S>`, and `RecvHalf<R>`.
    ///
    /// Used by [`synthesize_identifier`](Self::synthesize_identifier) to add a
    /// targeted suggestion when a `UseAfterMove` fires on a substrate binding.
    pub(super) fn ty_is_substrate_handle(ty: &Ty) -> bool {
        matches!(ty, Ty::Named { head: crate::TypeHead::Builtin(builtin), .. } if builtin.is_substrate_handle())
    }
}

/// How many times one declaration may grow on a render walk's path before
/// only its arguments are checked.
const GROWTH_LIMIT: usize = 4;

/// A structural render walk: the declaration instances on its current path,
/// and those it has finished.
#[derive(Default)]
struct RenderWalk {
    visiting: Vec<Ty>,
    done: HashSet<Ty>,
}

/// The number of type constructors in `ty`, which a growing instantiation
/// raises at each step.
fn type_size(ty: &Ty) -> usize {
    let size = std::cell::Cell::new(1);
    ty.any_child(&|child| {
        size.set(size.get() + type_size(child));
        false
    });
    size.get()
}

/// A part `:?` cannot spell, and the innermost type holding it that the
/// package can give `Display`.
struct Unrendered {
    part: Ty,
    owner: Option<Ty>,
}
