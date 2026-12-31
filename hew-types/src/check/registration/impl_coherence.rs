//! Source impl admission precedes associated-type and method publication.

use rustc_hash::FxHashMap as HashMap;

use hew_parser::ast::{ImplDecl, Span};

use super::super::types::{SourceImplDeclaration, SourceImplOrigin, TraitImplArgs};
use super::super::Checker;
use crate::def_table::PackageOrigin;
use crate::error::{TypeError, TypeErrorKind};
use crate::module_registry::ModuleAnchor;
use crate::{DeclarationKind, DeclarationOccurrence, DefId};

impl Checker {
    pub(in crate::check) fn assign_module_packages(&mut self) {
        let provider = self.input_provider.clone();
        let sources: Vec<_> = self
            .defs
            .modules()
            .filter(|(id, _)| !self.library_lowering.contains_key(id))
            .filter_map(|(module, _)| {
                self.defs
                    .module_source(module)
                    .map(|source| (module, source.to_path_buf()))
            })
            .collect();
        for (module, source) in sources {
            let Some(provider) = &provider else {
                let package = if self
                    .module_registry
                    .is_std_source(&source, self.defs.module_path(module))
                {
                    PackageOrigin::StandardLibrary
                } else {
                    PackageOrigin::Compilation
                };
                self.defs.set_module_package(module, package);
                continue;
            };
            match self
                .module_registry
                .package_anchor(&source, provider.as_ref())
            {
                Ok(anchor) => {
                    let package = match anchor {
                        ModuleAnchor::Std { .. } => PackageOrigin::StandardLibrary,
                        ModuleAnchor::Package { dir, .. } => PackageOrigin::Manifest(dir),
                        ModuleAnchor::Loose => PackageOrigin::Compilation,
                    };
                    self.defs.set_module_package(module, package);
                }
                Err(cause) => {
                    let mut error =
                        TypeError::new(TypeErrorKind::PackageManifest, 0..0, cause.message)
                            .with_suggestion(
                                "check that hew.toml is readable and fix any errors in it",
                            );
                    error.source_module = Some(source.display().to_string());
                    self.errors.push(error);
                }
            }
        }
    }

    pub(super) fn declaration_package(&self, declaration: DefId) -> PackageOrigin {
        self.defs
            .module(declaration)
            .map_or(PackageOrigin::StandardLibrary, |module| {
                self.defs.module_package(module).clone()
            })
    }

    fn impl_target_display(&self, target: &crate::Ty) -> String {
        fn surface(checker: &Checker, ty: &crate::Ty) -> crate::Ty {
            let mut ty = ty.map_children_pub(&|child| surface(checker, child));
            if let crate::Ty::Named {
                head: crate::TypeHead::Nominal(head) | crate::TypeHead::Actor(head),
                ..
            } = &mut ty
            {
                head.spelling = hew_parser::ast::Symbol::intern(
                    checker.defs.display(head.id.declaration()).as_ref(),
                );
            }
            ty
        }
        surface(self, target).user_facing().to_string()
    }

    fn orphan_impl_error(
        &self,
        declaration: DefId,
        trait_id: DefId,
        target: &crate::Ty,
        span: &Span,
    ) -> Option<TypeError> {
        let package = self.declaration_package(declaration);
        let receiver = match target.head() {
            Some(crate::TypeHead::Nominal(head) | crate::TypeHead::Actor(head)) => {
                Some(head.id.declaration())
            }
            _ => None,
        };
        let receiver_package = receiver.map_or(PackageOrigin::StandardLibrary, |owner| {
            self.declaration_package(owner)
        });
        if package == self.declaration_package(trait_id) || package == receiver_package {
            return None;
        }
        let trait_name = self.defs.display(trait_id);
        if target.is_structural_impl_receiver() || Self::is_blanket_target(target) {
            return Some(self.unowned_receiver_error(Some(trait_id), target, span));
        }
        let mut error = TypeError::new(
            TypeErrorKind::OrphanImpl,
            span.clone(),
            format!("cannot implement trait `{trait_name}` for `{}`: this package owns neither the trait nor the outer receiver type", self.impl_target_display(target)),
        ).with_suggestion("move the impl to the package defining the trait or receiver, or define a local wrapper type");
        for (owner, label) in std::iter::once((trait_id, "trait defined here"))
            .chain(receiver.map(|owner| (owner, "outer receiver type defined here")))
        {
            if let Some(site) = self.defs.site(owner) {
                let source = site
                    .module()
                    .and_then(|module| self.defs.module_source(module))
                    .map(|source| source.display().to_string());
                error = error.with_note_source(site.span(), label, source);
            }
        }
        Some(error)
    }

    /// Whether an impl targets a bare type parameter, and so every type.
    pub(in crate::check) fn is_blanket_target(target: &crate::Ty) -> bool {
        matches!(target.head(), Some(crate::TypeHead::Param(_)))
    }

    /// A tuple or array belongs to no package, and nor do all types together,
    /// so the trait's package is the only one that can implement a trait for
    /// one, and none can add inherent methods.
    fn unowned_receiver_error(
        &self,
        trait_id: Option<DefId>,
        target: &crate::Ty,
        span: &Span,
    ) -> TypeError {
        let receiver = self.impl_target_display(target);
        let Some(trait_id) = trait_id else {
            return TypeError::new(
                TypeErrorKind::OrphanImpl,
                span.clone(),
                format!("cannot add inherent methods to `{receiver}`: no package owns this type"),
            )
            .with_suggestion("declare a trait with these methods and implement it for this type");
        };
        let trait_name = self.defs.display(trait_id);
        let mut error = TypeError::new(
            TypeErrorKind::OrphanImpl,
            span.clone(),
            if Self::is_blanket_target(target) {
                format!("cannot implement trait `{trait_name}` for every type: only the package that defines the trait can")
            } else {
                format!("cannot implement trait `{trait_name}` for `{receiver}`: no package owns this type, so only the package that defines the trait can")
            },
        )
        .with_suggestion(if Self::is_blanket_target(target) {
            "declare a trait of your own"
        } else {
            "declare a trait of your own, or wrap the value in a type of your own"
        });
        if let Some(site) = self.defs.site(trait_id) {
            let source = site
                .module()
                .and_then(|module| self.defs.module_source(module))
                .map(|source| source.display().to_string());
            error = error.with_note_source(site.span(), "trait defined here", source);
        }
        error
    }

    pub(in crate::check) fn source_impl_declaration(&self, span: &Span) -> Option<DefId> {
        self.defs
            .declaration(DeclarationOccurrence::new_with_synthetic_ordinal(
                self.current_declaration_module(),
                span,
                self.current_item_ordinal,
                DeclarationKind::ImplBlock,
                0,
            ))
    }

    pub(in crate::check) fn source_impl_is_rejected(&self, span: &Span) -> bool {
        self.source_impl_declaration(span)
            .is_some_and(|declaration| self.rejected_impl_declarations.contains(&declaration))
    }

    fn impl_diagnostic_source(&self, declaration: DefId) -> Option<String> {
        self.defs
            .site(declaration)
            .and_then(DeclarationOccurrence::module)
            .and_then(|module| self.defs.module_source(module))
            .map(|source| source.display().to_string())
            .or_else(|| self.current_module.clone())
    }

    fn reject_source_impl(&mut self, declaration: DefId, mut error: TypeError) -> bool {
        error.source_module = self.impl_diagnostic_source(declaration);
        self.errors.push(error);
        self.rejected_impl_declarations.insert(declaration);
        false
    }

    // A package owns its additions. Distinct packages may supply the
    // same name, so only a lookup at the use site can find an ambiguity.
    fn same_impl_package(&self, left: &TraitImplArgs, right: &TraitImplArgs) -> bool {
        match (left.provider, right.provider) {
            (Some(a), Some(b)) => self.defs.same_package(a, b),
            _ => true,
        }
    }

    fn duplicate_impl_error(
        &self,
        id: &ImplDecl,
        span: &Span,
        head: &TraitImplArgs,
        owner: Option<DefId>,
        previous: SourceImplDeclaration,
    ) -> TypeError {
        if let Some(trait_id) = owner {
            let trait_name = self.defs.display(trait_id).to_string();
            let type_name = self.impl_target_display(&head.target);
            let first = self
                .defs
                .site(previous.declaration)
                .expect("admitted source impl has an occurrence");
            TypeError::new(
                TypeErrorKind::ConflictingTraitImpl {
                    trait_name: trait_name.clone(),
                    type_name: type_name.clone(),
                },
                span.clone(),
                format!("conflicting implementation of trait `{trait_name}` for `{type_name}`: the impl heads overlap"),
            )
            .with_note_source(first.span(), "previous implementation here", previous.source_module)
        } else {
            let method = id
                .methods
                .iter()
                .find(|method| previous.methods.contains_key(&method.name.name))
                .expect("conflicting inherent impls share a method");
            TypeError::new(
                TypeErrorKind::DuplicateDefinition,
                method.fn_span.clone(),
                format!("`{}` is defined multiple times for this type", method.name),
            )
            .with_note_source(
                previous.methods[&method.name.name].clone(),
                "previous definition here",
                previous.source_module,
            )
        }
    }

    /// Re-registration is identified by the block declaration.
    /// Bootstrap rows keep their prelude provenance on import revisits: an
    /// explicit source impl may override them, but not another source impl.
    #[expect(
        clippy::too_many_lines,
        reason = "validates and publishes one implementation admission transaction"
    )]
    pub(in crate::check) fn admit_source_impl(
        &mut self,
        id: &ImplDecl,
        span: &Span,
        origin: SourceImplOrigin,
    ) -> bool {
        let Some(declaration) = self.source_impl_declaration(span) else {
            self.report_error(
                TypeErrorKind::CheckerInvariant,
                span,
                "internal compiler error: source impl has no declaration identity. Report this compiler bug".to_string(),
            );
            return false;
        };
        if self.rejected_impl_declarations.contains(&declaration) {
            return false;
        }
        let target = self
            .current_impl_target()
            .expect("impl admission has a resolved receiver");
        let trait_ref = self.impl_trait_ref(id);
        let target = self.normalize_for_use(&target);
        let Some(receiver) = Self::impl_self_key(&target) else {
            // Target resolution owns the diagnostic for an invalid receiver.
            return true;
        };
        let owner = trait_ref.as_ref().map(|bound| bound.trait_id);
        if owner.is_some_and(|owner| {
            self.lang_items
                .get(crate::LangItem::Machine.key())
                .is_some_and(|binding| binding.trait_id == Some(owner))
        }) && !id
            .methods
            .iter()
            .any(|method| method.origin == hew_parser::ast::DeclarationOrigin::MachineCompanion)
        {
            let error = TypeError::new(
                TypeErrorKind::MachineDeclaration,
                span.clone(),
                "a handwritten implementation cannot replace the checked evaluator for `Machine`. Use a machine declaration to generate the interface",
            );
            return self.reject_source_impl(declaration, error);
        }
        if id.trait_bound.is_none()
            && origin == SourceImplOrigin::Source
            && !target
                .named_builtin()
                .is_some_and(|builtin| builtin.owns_method_surface(self.current_module.as_deref()))
            && self.declaration_package(declaration) != PackageOrigin::StandardLibrary
            && (target.named_builtin().is_some() || matches!(target, crate::Ty::Duration))
            && (id.methods.is_empty()
                || id.methods.iter().any(|method| {
                    !method
                        .attributes
                        .iter()
                        .any(|attr| attr.name == "extern_symbol")
                }))
            && !matches!(&id.target_type.0, hew_parser::ast::TypeExpr::Named { path, .. }
                if matches!(self.resolve_type_path(path), Some(super::super::scope::Resolution::Nominal(name))
                    if self.defs.kind(name.declaration()) == DeclarationKind::TypeAlias))
        {
            let error = TypeError::new(
                TypeErrorKind::ImplReceiver,
                id.target_type.1.clone(),
                format!(
                    "only the standard library can add inherent methods to `{}`",
                    target.user_facing()
                ),
            )
            .with_suggestion("declare a trait of your own and implement it for this type");
            return self.reject_source_impl(declaration, error);
        }
        if id.trait_bound.is_none() && target.is_structural_impl_receiver() {
            let error = self.unowned_receiver_error(None, &target, span);
            return self.reject_source_impl(declaration, error);
        }
        if id.trait_bound.is_none() && Self::is_blanket_target(&target) {
            let error = TypeError::new(
                TypeErrorKind::BlanketImpl,
                span.clone(),
                "cannot add inherent methods to every type".to_string(),
            )
            .with_suggestion(
                "declare a trait with these methods and implement it: `impl<T> Trait for T`",
            );
            return self.reject_source_impl(declaration, error);
        }
        if let Some(predicate @ (crate::Predicate::Send | crate::Predicate::Sync)) =
            owner.and_then(crate::DefTable::as_predicate)
        {
            let name = predicate.spelling();
            let error = TypeError::new(
                TypeErrorKind::DerivedPredicateImpl,
                span.clone(),
                format!(
                    "`{name}` cannot be implemented: the compiler derives it from a type's \
                     fields, so a type is `{name}` exactly when all of its fields are"
                ),
            );
            return self.reject_source_impl(declaration, error);
        }
        if owner.and_then(crate::DefTable::as_predicate) == Some(crate::Predicate::Num) {
            let error = TypeError::new(
                TypeErrorKind::DerivedPredicateImpl,
                span.clone(),
                "`Num` cannot be implemented: it holds exactly for the built-in integer and \
                 float types"
                    .to_string(),
            );
            return self.reject_source_impl(declaration, error);
        }
        let key = (receiver, owner);
        if self
            .source_impl_declarations
            .get(&key)
            .is_some_and(|rows| rows.iter().any(|row| row.declaration == declaration))
        {
            return true;
        }
        let mut methods = HashMap::default();
        for method in &id.methods {
            if let Some(previous) = methods.insert(method.name.name, method.fn_span.clone()) {
                let source = self.impl_diagnostic_source(declaration);
                let error = TypeError::new(
                    TypeErrorKind::DuplicateDefinition,
                    method.fn_span.clone(),
                    format!("`{}` is defined multiple times in this impl", method.name),
                )
                .with_note_source(previous, "previous definition here", source);
                return self.reject_source_impl(declaration, error);
            }
        }
        // An unresolved trait is not an inherent impl; its normal trait
        // resolution diagnostic must not acquire an unrelated method conflict.
        if id.trait_bound.is_some() && trait_ref.is_none() {
            return true;
        }
        let params =
            self.source_parameter_heads(id.type_params.as_deref().unwrap_or_default(), span);
        let bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        let head = TraitImplArgs {
            provider: self.current_declaration_module(),
            target,
            args: trait_ref.as_ref().map_or_else(Vec::new, |bound| {
                bound
                    .args
                    .iter()
                    .map(|arg| self.normalize_for_use(arg))
                    .collect()
            }),
            params,
            bounds,
            methods: HashMap::default(),
        };
        let replaces_prelude = self.source_impl_declarations.get(&key).is_some_and(|rows| {
            rows.iter()
                .any(|row| row.origin == SourceImplOrigin::Prelude && head.same_head(&row.head))
        });
        if origin == SourceImplOrigin::Source && !replaces_prelude {
            if let Some(error) = owner.and_then(|trait_id| {
                self.orphan_impl_error(declaration, trait_id, &head.target, span)
            }) {
                return self.reject_source_impl(declaration, error);
            }
        }
        let previous = self
            .source_impl_declarations
            .iter()
            .filter(|((receiver, trait_id), _)| {
                *trait_id == owner && (owner.is_some() || receiver == &key.0)
            })
            .flat_map(|(_, rows)| rows)
            .filter(|row| {
                row.origin == origin
                    && (if owner.is_some() {
                        head.overlaps(&row.head)
                    } else {
                        head.same_head(&row.head)
                    })
                    && (owner.is_some()
                        || (methods.keys().any(|name| row.methods.contains_key(name))
                            && self.same_impl_package(&head, &row.head)))
            })
            // Several can overlap. Name the first one declared.
            .min_by_key(|row| row.declaration)
            .cloned();
        if let Some(previous) = previous {
            let error = self.duplicate_impl_error(id, span, &head, owner, previous);
            return self.reject_source_impl(declaration, error);
        }
        let source_module = self.impl_diagnostic_source(declaration);
        self.source_impl_declarations
            .entry(key)
            .or_default()
            .push(SourceImplDeclaration {
                declaration,
                origin,
                head,
                methods,
                source_module,
            });
        true
    }
}
