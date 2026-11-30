//! Function and extern registration.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn register_fn_entry(&mut self, name: &str, func: &FnDecl) -> ItemId {
        let id = self.ids.item();
        let return_ty = func
            .return_type
            .as_ref()
            .map_or(ResolvedTy::Unit, |ty| self.lower_type(ty));
        let param_tys = func
            .params
            .iter()
            .map(|p| hew_types::CallableParameter {
                ty: self.lower_type(&p.ty),
                ownership: hew_types::ParameterOwnership::from_consume(p.is_consume),
            })
            .collect();
        let type_params = self
            .source_type_parameters(&func.fn_span, func.type_params.as_ref().map_or(0, Vec::len));
        let type_params = self.associated_type_schemas.binders(&type_params);
        self.fn_registry.insert(
            name.to_string(),
            FnEntry {
                id,
                return_ty,
                params: param_tys,
                type_params,
            },
        );
        id
    }

    /// Register a source free function and bind its checker declaration to
    /// the emitted entry. A symbol collision can overwrite `fn_registry`, but
    /// a later value use will detect the changed `ItemId` rather than selecting
    /// the wrong declaration.
    pub(super) fn register_declared_fn_entry(
        &mut self,
        symbol: &str,
        func: &FnDecl,
        item_span: &Span,
    ) -> ItemId {
        let declaration =
            self.source_declaration(item_span, hew_types::DeclarationKind::Function, 0);
        let symbol = declaration.map_or_else(
            || symbol.to_string(),
            |declaration| {
                // A quoted file import is spliced into the root item stream,
                // but its declaration still belongs to the imported file.
                // Keep that owner's symbol even when it declares `main` or a
                // same-spelled private helper from another file.
                if self.defs.module(declaration) == self.defs.root_module() {
                    self.defs.linkage_name(declaration, symbol)
                } else {
                    crate::symbol::declaration_symbol(&self.defs, declaration)
                }
            },
        );
        let id = self.register_fn_entry(&symbol, func);
        if let Some(declaration) = declaration {
            if let Some(entry) = self.fn_registry.get(&symbol).cloned() {
                self.source_fn_entries.insert(declaration, (symbol, entry));
            }
        }
        id
    }

    pub(super) fn register_impl_method_fn_entry(
        &mut self,
        self_type_name: &str,
        method: &FnDecl,
        impl_type_params: &[hew_types::ParamHead],
    ) {
        let symbol = self
            .source_declaration(&method.fn_span, hew_types::DeclarationKind::ImplMethod, 0)
            .map_or_else(
                || {
                    crate::node::HirImplBlock::method_symbol(
                        self_type_name,
                        method.name.name.as_str(),
                    )
                },
                |declaration| {
                    self.emitted_impl_method_symbol(
                        declaration,
                        self_type_name,
                        method.name.name.as_str(),
                    )
                },
            );
        self.register_impl_method_fn_entry_at(method, impl_type_params, &symbol);
    }

    /// Register a declaration-disambiguated method body under its exact
    /// emitted symbol, preserving the ordinary method signature rules.
    pub(super) fn register_impl_method_fn_entry_at(
        &mut self,
        method: &FnDecl,
        impl_type_params: &[hew_types::ParamHead],
        symbol: &str,
    ) {
        self.register_fn_entry(symbol, method);
        if Self::is_var_self_method(method) {
            if let Some(entry) = self.fn_registry.get_mut(symbol) {
                let Some(receiver_ty) = entry.params.first().cloned() else {
                    unreachable!(
                        "var-self method `{symbol}` was registered without a receiver parameter"
                    );
                };
                entry.return_ty =
                    Self::var_self_dual_return_ty(entry.return_ty.clone(), receiver_ty.ty);
            }
        }
        if impl_type_params.is_empty() {
            return;
        }
        if let Some(entry) = self.fn_registry.get_mut(symbol) {
            let method_type_params = std::mem::take(&mut entry.type_params);
            entry
                .type_params
                .reserve(impl_type_params.len() + method_type_params.len());
            entry.type_params.extend(impl_type_params.iter().copied());
            entry.type_params.extend(method_type_params);
            entry.type_params = self.associated_type_schemas.binders(&entry.type_params);
        }
    }

    /// Register an `extern "..." { fn ...; }` declaration in `fn_registry`
    /// so call sites resolve the bare name to an item just like a regular
    /// `fn`. Extern fns are monomorphic (no type params) and have no body
    /// — codegen pre-declares the LLVM symbol with external linkage.
    pub(super) fn register_extern_fn_entry(
        &mut self,
        decl: &hew_parser::ast::ExternFnDecl,
    ) -> ItemId {
        let id = self.ids.item();
        let return_ty = decl
            .return_type
            .as_ref()
            .map_or(ResolvedTy::Unit, |ty| self.lower_type(ty));
        let param_tys = decl
            .params
            .iter()
            .map(|p| hew_types::CallableParameter {
                ty: self.lower_type(&p.ty),
                ownership: hew_types::ParameterOwnership::from_consume(p.is_consume),
            })
            .collect();
        self.fn_registry.insert(
            decl.name.to_string(),
            FnEntry {
                id,
                return_ty,
                params: param_tys,
                type_params: Vec::new(),
            },
        );
        id
    }

    pub(super) fn register_declared_extern_fn_entry(
        &mut self,
        decl: &hew_parser::ast::ExternFnDecl,
        block_span: &Span,
        ordinal: usize,
    ) {
        self.register_extern_fn_entry(decl);
        if let Some(declaration) = self.source_declaration(
            block_span,
            hew_types::DeclarationKind::ExternFunction,
            ordinal,
        ) {
            if let Some(entry) = self.fn_registry.get(decl.name.name.as_str()).cloned() {
                self.source_fn_entries
                    .insert(declaration, (decl.name.to_string(), entry));
            }
        }
    }
}
