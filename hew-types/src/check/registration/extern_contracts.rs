//! Checker methods grouped by responsibility: extern contracts.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::ImportBindingKey;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::BuiltinType;
use hew_parser::ast::Ident;
use hew_parser::ast::WireMetadata;

impl Checker {
    /// Ingest a `#[extern_symbol("…")]` attribute.
    ///
    /// The parser already validated the attachment position. On a malformed
    /// template this emits [`TypeErrorKind::InvalidExternSymbolTemplate`]
    /// and returns `None`, so the `FnSig` records no template and the call
    /// site surfaces as an unresolved symbol rather than silently routing
    /// through a malformed template.
    pub(in crate::check) fn ingest_extern_symbol_attrs(
        &mut self,
        attrs: &[Attribute],
    ) -> Option<crate::extern_symbol::ExternSymbolSpec> {
        let attr = attrs.iter().find(|a| a.name == "extern_symbol")?;
        // The parser accepts only a single positional string argument; if a
        // malformed shape slips through, fail closed with a diagnostic
        // rather than panic.
        let raw_payload = match attr.args.as_slice() {
            [AttributeArg::Positional(s)] => s.as_str(),
            [] => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::InvalidExternSymbolTemplate {
                        reason: "missing template string — expected `#[extern_symbol(\"...\")]`"
                            .to_string(),
                    },
                    attr.span.clone(),
                    "`#[extern_symbol]` requires a single string argument naming the C-ABI \
                     runtime symbol (with optional `{T}` placeholders for per-monomorphization \
                     dispatch)"
                        .to_string(),
                ));
                return None;
            }
            _ => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::InvalidExternSymbolTemplate {
                        reason: "expected exactly one positional string argument".to_string(),
                    },
                    attr.span.clone(),
                    "`#[extern_symbol(\"hew_symbol\")]` accepts exactly one positional string \
                     argument; multi-argument and key-value forms are not part of the W3.001 \
                     grammar"
                        .to_string(),
                ));
                return None;
            }
        };
        match crate::extern_symbol::ExternSymbolTemplate::parse(raw_payload) {
            Ok(template) => Some(crate::extern_symbol::ExternSymbolSpec {
                template,
                span: attr.span.clone(),
            }),
            Err(err) => {
                let reason = err.reason();
                self.errors.push(TypeError::new(
                    TypeErrorKind::InvalidExternSymbolTemplate {
                        reason: reason.clone(),
                    },
                    attr.span.clone(),
                    format!("invalid `#[extern_symbol]` template: {reason}"),
                ));
                None
            }
        }
    }

    /// Resolve an extern callable's nominal types to the registered source
    /// declaration used by field annotations and ordinary callable signatures.
    pub(super) fn resolve_extern_signature_nominals(&self, ty: &Ty) -> Ty {
        match ty {
            Ty::Named { head, args, .. } => {
                let name = head.registry_key();
                // The callable consumes source values, including fields from
                // peer files assembled into this module. Resolve their registered
                // declaration rather than substituting the ABI contract's file
                // provenance. Already-qualified source identities stay intact.
                let resolved = self.canonical_nominal_name(name).or_else(|| {
                    (!name.contains('.') && self.extern_nominal_file_owner(name).is_none())
                        .then(|| self.extern_nominal_imported_owner(name))
                        .flatten()
                });
                let args = args
                    .iter()
                    .map(|arg| self.resolve_extern_signature_nominals(arg))
                    .collect();
                let selected = match head {
                    crate::TypeHead::Nominal(_) => resolved
                        .as_deref()
                        .and_then(|path| self.lookup_declaration(path))
                        .map_or(*head, |id| {
                            self.head_of_declaration(crate::NominalId::of_declaration(id))
                        }),
                    _ => *head,
                };
                Ty::named_head(selected, args)
            }
            _ => ty.map_children_pub(&|child| self.resolve_extern_signature_nominals(child)),
        }
    }

    /// FILE-lexical nominal authority: the item's own declaring file first,
    /// then exactly one sibling file of the declaring module.
    ///
    /// The item's own file is known only inside the per-item registration
    /// frame; outside it the sibling rule alone still decides, which is what
    /// lets source type expressions ask the same question extern signatures do.
    pub(in crate::check) fn extern_nominal_file_owner(&self, name: &str) -> Option<String> {
        let declares = |source: &std::path::PathBuf| {
            self.file_type_decls
                .get(source)
                .is_some_and(|declared| declared.contains(name))
        };
        if let Some(file) = self.current_item_source.as_ref() {
            if declares(file) {
                return Some(format!(
                    "{}.{name}",
                    self.defs.module_path_for_source(file)?
                ));
            }
        }
        let sources = self
            .module_source_paths
            .get(self.current_module.as_deref()?)?;
        let mut declaring = sources.iter().filter(|source| declares(source));
        let single = declaring.next()?;
        if declaring.next().is_some() {
            return None;
        }
        Some(format!(
            "{}.{name}",
            self.defs.module_path_for_source(single)?
        ))
    }

    /// Diagnostic routing token for an item declared in `file` under
    /// `module`: the file's own path when it is NOT the module's primary
    /// source (a peer file of a directory module), else `None` (the module
    /// identity routes as before). The CLI/LSP source maps carry an entry per
    /// source file keyed by this exact rendering.
    pub(in crate::check) fn item_file_routing_token(
        &self,
        module: Option<&str>,
        file: Option<&std::path::PathBuf>,
    ) -> Option<String> {
        let file = file?;
        let primary = self.module_source_paths.get(module?)?.first()?;
        (file != primary).then(|| file.display().to_string())
    }

    /// Capture the source identity that diagnostic emission must use after the
    /// current item frame has been cleared. Peer files need their path rather
    /// than the assembled directory module's identity.
    pub(in crate::check) fn current_diagnostic_source_module(&self) -> Option<String> {
        self.item_file_routing_token(
            self.current_module.as_deref(),
            self.current_item_source.as_ref(),
        )
        .or_else(|| self.current_module.clone())
    }

    /// Resolve one extern declaration against the single-owner table:
    /// mint the symbol's contract, or run the canonicalized
    /// structural compare against the established one — adopt on agreement,
    /// register-then-report on conflict. The compare ALWAYS runs for a
    /// further declaration of an established symbol (no span-based
    /// same-site shortcut: a byte-offset span carries no file identity, and
    /// peer files of one directory module can align spans exactly).
    pub(super) fn resolve_extern_contract(
        &mut self,
        block_span: &Span,
        declaration_ordinal: usize,
        source_symbol: &str,
        sig: &FnSig,
        f: &hew_parser::ast::ExternFnDecl,
    ) -> Option<crate::DefId> {
        let declaration = self.require_declaration_occurrence(
            block_span,
            crate::DeclarationKind::ExternFunction,
            declaration_ordinal,
        )?;
        if source_symbol.is_empty() {
            // Template declarations (`#[extern_symbol("…{T}…")]`) have no
            // call-independent symbol and therefore no symbol-keyed contract
            // slot; they still register as extern declarations (call-target
            // resolution, `unsafe` gating).
            self.extern_table.register_detached_declaration(
                declaration,
                String::new(),
                self.current_module.clone(),
            );
            return Some(declaration);
        }
        // Resolve the candidate signature's nominal identities NOW, in the
        // declaring item's own lexical context. The
        // contract stores resolved signatures, so every later comparison is
        // identity equality — no compare-time spelling repair, whose context
        // would be the SECOND declaration's, not the declarer's.
        let resolved_params = sig
            .params
            .iter()
            .map(|parameter| parameter.map(|ty| extern_contract_nominal_identity(self, ty)))
            .collect::<Vec<_>>();
        let resolved_return = extern_contract_nominal_identity(self, &sig.return_type);
        let Some((established_id, established)) = self
            .extern_table
            .established(source_symbol)
            .map(|(id, contract)| (id, contract.clone()))
        else {
            self.extern_table.mint(crate::extern_table::ExternContract {
                owner: declaration,
                symbol: source_symbol.to_string(),
                params: resolved_params,
                return_type: resolved_return,
                is_variadic: f.is_variadic,
                span: f.span.clone(),
                declaring_module: self.current_module.clone(),
                declaring_source: self.current_item_source.clone(),
            });
            return Some(declaration);
        };
        let agrees = established.params == resolved_params
            && established.return_type == resolved_return
            && established.is_variadic == f.is_variadic;
        if agrees {
            // Single-owner property: a further agreeing declaration becomes
            // another name of the ONE established ABI contract, keeping its
            // OWN provenance (declaring module, endpoint).
            self.extern_table.adopt_declaration(
                declaration,
                source_symbol.to_string(),
                self.current_module.clone(),
                established_id,
            );
        } else {
            // Register FIRST, report second: the conflicting declaration
            // must keep its `unsafe` gate and call-target endpoint while the
            // hard error propagates (the unsafe registry is not conditional
            // on ABI agreement).
            self.extern_table.register_detached_declaration(
                declaration,
                source_symbol.to_string(),
                self.current_module.clone(),
            );
            self.report_extern_contract_conflict(
                source_symbol,
                &established,
                &resolved_params,
                &resolved_return,
                f,
            );
        }
        Some(declaration)
    }

    /// Report a declaration whose signature disagrees with the symbol's
    /// established contract, attributing both sides to their declaring FILES.
    pub(super) fn report_extern_contract_conflict(
        &mut self,
        source_symbol: &str,
        established: &crate::extern_table::ExternContract,
        resolved_params: &[crate::CallableParameter<Ty>],
        resolved_return: &Ty,
        f: &hew_parser::ast::ExternFnDecl,
    ) {
        let established_description = extern_signature_description(
            &established.params,
            &established.return_type,
            established.is_variadic,
        );
        // Describe the RESOLVED identities — the things actually compared —
        // so two same-leaf nominals from different declaring files render
        // distinguishably (`pkg.Tok` vs `pkg.aaa.Tok`), never as one
        // spelling conflicting with itself.
        let conflicting =
            extern_signature_description(resolved_params, resolved_return, f.is_variadic);
        // File-accurate attribution: item spans are
        // file-relative byte offsets, so a declaration living in a peer
        // file of a directory module must route to THAT file, never the
        // module's primary source. The routing token is the declaring
        // file itself when it differs from the module's primary file;
        // otherwise the module identity routes as before.
        let error_token = self
            .item_file_routing_token(
                self.current_module.as_deref(),
                self.current_item_source.as_ref(),
            )
            .or_else(|| self.current_module.clone());
        let note_token = self
            .item_file_routing_token(
                established.declaring_module.as_deref(),
                established.declaring_source.as_ref(),
            )
            .or_else(|| established.declaring_module.clone());
        self.errors.push(TypeError { fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind: TypeErrorKind::ConflictingExternDeclaration {
                symbol_name: source_symbol.to_string(),
            },
            span: f.span.clone(),
            message: format!(
                "extern symbol `{source_symbol}` has conflicting declarations: \
                 `{conflicting}` does not match the established `{established_description}`"
            ),
            notes: vec![
                (
                    established.span.clone(),
                    format!(
                        "the first declaration of `{source_symbol}` established `{established_description}`"
                    ),
                    note_token,
                ),
                (
                    f.span.clone(),
                    "extern \"C\" symbol declarations are program-wide unique: the linker \
                     binds every call site to one implementation, so a redeclaration must \
                     match the established contract exactly, even if this declaration is \
                     never called"
                        .to_string(),
                    error_token.clone(),
                ),
            ],
            suggestions: vec![format!(
                "make every declaration of `{source_symbol}` use exactly `{established_description}`"
            )],
            source_module: error_token,
        });
    }

    /// Establish the extern declaration identity of a registry-loaded C
    /// function and register its `unsafe` gate.
    ///
    /// Registry metadata and codegen-intercepted witnesses publish these
    /// functions under `key` in `fn_sigs` and the `unsafe` gate resolves a
    /// call by that same key, so the declaration path is `key`. Shipped
    /// modules routinely re-export one runtime symbol, so a bare path that is
    /// already established is the same declaration reached through a second
    /// mirror, not a conflict; a source declaration already gating `key`
    /// keeps its own record.
    pub(super) fn declare_contractless_extern(
        &mut self,
        module: crate::ModuleId,
        module_path: &str,
        name: hew_parser::ast::Symbol,
        key: &str,
    ) -> Option<crate::DefId> {
        let declaration = if let Some(existing) = self.lookup_declaration(key) {
            existing
        } else {
            // One occurrence per source-less extern declaration in this
            // module. The registry mirror and the layout witnesses are two
            // inventories that both declare here; a per-inventory ordinal
            // made them collide, and `declare` resolves a collision to the
            // ESTABLISHED declaration, so the second inventory's rows
            // silently adopted the first's identities and endpoints.
            let ordinal = self
                .contractless_extern_occurrences
                .entry(module)
                .or_insert(0);
            let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                Some(module),
                &(0..0),
                *ordinal,
                crate::DeclarationKind::ExternFunction,
                0,
            );
            *ordinal += 1;
            match self
                .defs
                .declare(occurrence, Ident::from_symbol(name), None, key)
            {
                Ok(declaration) => declaration,
                Err(error) => {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::CheckerInvariant,
                        0..0,
                        format!("extern declaration `{key}` in `{module_path}`: {error}. Report this compiler bug"),
                    ));
                    return None;
                }
            }
        };
        if !self.extern_table.requires_unsafe(declaration) {
            self.extern_table.register_contractless_declaration(
                declaration,
                key.to_string(),
                Some(module_path.to_string()),
            );
        }
        Some(declaration)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "extern registration validates ABI authority and records lifecycle provenance"
    )]
    pub(in crate::check) fn register_extern_block(&mut self, eb: &ExternBlock, block_span: &Span) {
        // `extern "rt"` is the Hew-side declaration surface for runtime
        // functions. Validate each declared symbol against the `stable`
        // section of scripts/runtime-export-classification.toml. Fail-closed: an
        // unclassified symbol is a hard error so the failure surfaces at check
        // time rather than at link time or (worse) silently routing to a wrong
        // runtime entry.
        //
        // `extern "C"` remains the raw user FFI surface (unsafe, no
        // validation). No foreign unwinding may cross a Hew frame.
        if crate::CallableFailureDomain::for_extern_abi(&eb.abi).is_none() {
            self.errors.push(TypeError::new(
                TypeErrorKind::ExternAbi,
                block_span.clone(),
                format!("unsupported extern ABI `{}`. Use `extern \"C\"` or `extern \"rt\"`, which cannot unwind across Hew frames", eb.abi),
            ));
        }
        if eb.abi == "rt" {
            let stable = crate::jit_symbols::stable_symbols();
            for f in &eb.functions {
                if !stable.contains(f.name.name.as_str()) {
                    self.errors.push(TypeError {
                        fixes: Vec::new(),
                        severity: crate::error::Severity::Error,
                        kind: TypeErrorKind::ExternRtSymbolUnclassified {
                            symbol_name: f.name.to_string(),
                            hint: format!(
                                "add `\"{}\"` to the `stable` list in \
                                 scripts/runtime-export-classification.toml, \
                                 or use `extern \"C\"` for raw FFI symbols \
                                 that are not part of the Hew runtime export ABI",
                                f.name
                            ),
                        },
                        span: f.span.clone(),
                        message: format!(
                            "`extern \"rt\" fn {}` names a symbol outside the stable \
                             runtime export ABI — only symbols classified as `stable` \
                             in scripts/runtime-export-classification.toml may appear in \
                             `extern \"rt\"` blocks",
                            f.name
                        ),
                        notes: vec![(
                            f.span.clone(),
                            "The `non-declarable` classification covers compiler-emitted, \
                             lifecycle, and shutdown symbols. None of these may be named \
                             by user code in `extern \"rt\"` blocks."
                                .to_string(),
                            self.current_module.clone(),
                        )],
                        suggestions: vec![format!(
                            "add `\"{}\"` to the `stable` list in \
                             scripts/runtime-export-classification.toml",
                            f.name
                        )],
                        source_module: self.current_module.clone(),
                    });
                }
            }
        }

        for (declaration_ordinal, f) in eb.functions.iter().enumerate() {
            let mut hole_vars = Vec::new();
            let param_names = f.params.iter().map(|p| p.name.to_string()).collect();
            let params: Vec<Ty> = f
                .params
                .iter()
                .map(|p| {
                    self.resolve_registered_annotation_ty_with_context(
                        &p.ty,
                        &mut hole_vars,
                        TypeResolutionContext::ExternSignature,
                    )
                })
                .collect();
            let return_type = f.return_type.as_ref().map_or(Ty::Unit, |ret| {
                self.resolve_registered_annotation_ty_with_context(
                    ret,
                    &mut hole_vars,
                    TypeResolutionContext::ExternSignature,
                )
            });
            for (index, ty) in params.iter().chain([&return_type]).enumerate() {
                let Some(reason) = unmarshallable_extern_ty(ty) else {
                    continue;
                };
                let span = f
                    .params
                    .get(index)
                    .map_or_else(|| f.span.clone(), |param| param.ty.1.clone());
                let position = if index < f.params.len() {
                    format!("parameter {index}")
                } else {
                    "return type".to_string()
                };
                self.errors.push(TypeError::new(
                    TypeErrorKind::ExternAbi,
                    span,
                    format!(
                        "`extern fn {}` {position} is `{}`, which {reason} and has no C-ABI representation. Pass C scalars across the boundary and assemble the value in Hew",
                        f.name,
                        ty.user_facing()
                    ),
                ));
            }
            let mut sig = FnSig {
                param_names,
                params: params
                    .into_iter()
                    .zip(&f.params)
                    .map(|(ty, parameter)| crate::CallableParameter {
                        ty,
                        ownership: crate::ParameterOwnership::from_consume(parameter.is_consume),
                    })
                    .collect(),
                return_type,
                extern_symbol: self.ingest_extern_symbol_attrs(&f.attributes),
                variadic: f.is_variadic,
                ..FnSig::default()
            };
            let source_symbol = sig.extern_symbol.as_ref().map_or_else(
                || f.name.to_string(),
                |spec| {
                    if spec.template.is_monomorphic() {
                        spec.template.raw.clone()
                    } else {
                        String::new()
                    }
                },
            );
            let source_symbol_template = sig
                .extern_symbol
                .as_ref()
                .filter(|spec| !spec.template.is_monomorphic())
                .map(|spec| spec.template.clone());
            // Call sites type against the registered source declaration, just
            // as field annotations do. The ABI contract separately checks the
            // declaring file's provenance when comparing repeated symbols.
            // Template declarations carry signature type holes, not concrete
            // nominals — leave them untouched.
            if !source_symbol.is_empty() {
                sig.params = sig
                    .params
                    .iter()
                    .map(|parameter| parameter.map(|ty| self.resolve_extern_signature_nominals(ty)))
                    .collect();
                sig.return_type = self.resolve_extern_signature_nominals(&sig.return_type);
            }
            let Some(declaration) = self.resolve_extern_contract(
                block_span,
                declaration_ordinal,
                &source_symbol,
                &sig,
                f,
            ) else {
                continue;
            };
            self.bind_std_runtime_extern(declaration, &source_symbol, &sig, f);
            self.record_fn_sig_inference_holes(declaration, hole_vars);
            self.insert_fn_sig(declaration, sig);
            if f.is_offload() {
                self.pending_offloads
                    .push(crate::check::types::PendingOffload {
                        blocking_on: blocking_on_arguments(eb, f),
                        declaration,
                        span: f.span.clone(),
                        source_module: self.current_module.clone(),
                        variadic: f.is_variadic,
                        consumes: f.params.iter().any(|parameter| parameter.is_consume),
                    });
            }
            if !self
                .source_extern_declarations
                .iter()
                .any(|existing| existing.declaration == declaration)
            {
                self.source_extern_declarations
                    .push(SourceExternDeclaration {
                        plain_c: eb.abi == "C" && !f.is_offload(),
                        declaration,
                        symbol: source_symbol,
                        symbol_template: source_symbol_template,
                        declaring_module: self.current_module.clone(),
                        declaring_file: self.current_module_idx,
                        direct_import_modules: self.current_module_direct_imports.clone(),
                    });
            }

            self.record_root_value_binding(f.name.name.as_str());
        }
    }

    /// Bind a shipped declaration to its runtime operation after ordinary
    /// name resolution and before any call can select its endpoint.
    fn bind_std_runtime_extern(
        &mut self,
        declaration: crate::DefId,
        endpoint: &str,
        sig: &FnSig,
        source: &hew_parser::ast::ExternFnDecl,
    ) {
        use crate::RuntimeCallFamily as Family;

        let Some(module) = self.defs.module(declaration) else {
            return;
        };
        if !self.defs.is_standard_library(module) {
            return;
        }
        let Some(family) = Family::from_c_symbol(self.defs.name(declaration).as_str()) else {
            return;
        };
        if !family.is_std_extern_family() {
            return;
        }
        let valid = (!matches!(family, Family::Semaphore(_))
            || Some(module) == self.defs.module_for_path("std.semaphore"))
            && endpoint == family.c_symbol()
            && !source.is_variadic
            && !source.is_offload()
            && self.std_runtime_extern_signature_matches(family, sig);
        // Lifecycle forwarding resolves an exact release declaration.
        // Its already validated contract still reaches SIR via the owner.
        if valid
            && (family == Family::FileRead(crate::runtime_call::FileReadOp::Close)
                || matches!(family, Family::Tcp(op) if op.is_release()))
        {
            return;
        }
        let selection = valid.then_some(family).ok_or(());
        if self
            .extern_table
            .bind_runtime_family(declaration, selection)
        {
            self.report_error(
                TypeErrorKind::MalformedStdSource,
                &source.span,
                format!(
                    "standard-library extern `{}` does not match the runtime signature for `{}`",
                    self.defs.path(declaration),
                    family.c_symbol(),
                ),
            );
        }
    }

    pub(super) fn bind_std_runtime_extern_method(
        &mut self,
        declaration: crate::DefId,
        receiver: &Ty,
        signature: &FnSig,
        span: &Span,
    ) {
        let Some(extern_symbol) = &signature.extern_symbol else {
            return;
        };
        let name = self.defs.name(declaration);
        let endpoint = &extern_symbol.template.raw;
        let (family, valid) = if let Some(op) =
            crate::runtime_call::ServiceOp::extern_method(receiver, name.as_str())
        {
            (
                crate::RuntimeCallFamily::Service(op),
                op.matches_extern_method(endpoint, signature),
            )
        } else if let Some(contract) =
            crate::runtime_call::std_extern_method_contract(receiver, name.as_str())
        {
            (
                contract.family,
                contract.has_receiver != signature.associated
                    && !signature.consumes_receiver
                    && !signature.requires_mutable_receiver
                    && signature.type_params.is_empty()
                    && contract.matches_signature(
                        endpoint,
                        &signature.params,
                        &signature.return_type,
                    ),
            )
        } else {
            return;
        };
        let selection = valid.then_some(family).ok_or(());
        if self
            .extern_table
            .bind_runtime_family(declaration, selection)
        {
            self.report_error(
                TypeErrorKind::MalformedStdSource,
                span,
                format!(
                    "standard-library extern `{}` does not match the runtime signature for `{}`",
                    self.defs.path(declaration),
                    family.c_symbol(),
                ),
            );
        }
    }

    fn std_runtime_extern_signature_matches(
        &self,
        family: crate::RuntimeCallFamily,
        signature: &FnSig,
    ) -> bool {
        let resolve = |ty: &Ty| {
            ResolvedTy::from_ty(&self.subst.resolve(ty)).map(|ty| {
                restore_member_opacity(ty, &self.defs, &|id| {
                    self.class_declarations().is_opaque_type(id)
                })
            })
        };
        let Ok(params) = signature
            .params
            .iter()
            .map(|parameter| resolve(&parameter.ty))
            .collect::<Result<Vec<_>, _>>()
        else {
            return false;
        };
        let Ok(result) = resolve(&signature.return_type) else {
            return false;
        };
        let consuming: Vec<_> = signature
            .params
            .iter()
            .map(|parameter| parameter.ownership == crate::ParameterOwnership::Consume)
            .collect();
        family.matches_source_extern_signature(&self.defs, &params, &result, &consuming)
    }

    /// Both pools require independent copies except for the resource loan,
    /// which pins its single owner through cancellation and completion.
    pub(in crate::check) fn validate_offload_declarations(&mut self) {
        for pending in std::mem::take(&mut self.pending_offloads) {
            let name = self.defs.path(pending.declaration).to_string();
            let mut refusals = Vec::new();
            if pending.variadic {
                refusals.push("is variadic".to_string());
            }
            if pending.consumes {
                refusals.push("has a `consume` parameter".to_string());
            }
            let mut kind = crate::extern_table::OffloadKind::Shared;
            if let Some(signature) = self.fn_sigs.get(&pending.declaration) {
                if let Some(arguments) = &pending.blocking_on {
                    match self.blocking_on_contract(&pending, signature, arguments) {
                        Ok(contract) => kind = contract,
                        Err(reason) => refusals.push(reason),
                    }
                }
                for (index, ty) in signature.params.iter().enumerate() {
                    if pending.blocking_on.is_some()
                        && matches!(kind, crate::extern_table::OffloadKind::Shared)
                    {
                        // A malformed loan already has a precise diagnostic.
                        break;
                    }
                    if kind.borrows(index) {
                        continue;
                    }
                    if let Some(reason) = self.offload_refusal(&ty.ty) {
                        refusals.push(format!(
                            "parameter {index} is `{}`, which {reason}",
                            ty.ty.user_facing()
                        ));
                    }
                }
                let result = &signature.return_type;
                if *result != Ty::Unit {
                    if let Some(reason) = self.offload_refusal(result) {
                        refusals.push(format!(
                            "returns `{}`, which {reason}",
                            result.user_facing()
                        ));
                    }
                }
            }
            if refusals.is_empty() {
                self.extern_table.mark_offload(pending.declaration, kind);
                continue;
            }
            let (attr, diagnostic, help) = if pending.blocking_on.is_some() {
                (
                    "blocking_on",
                    TypeErrorKind::BlockingOnSignature,
                    "name one borrowed `#[opaque] #[resource]` parameter and use copyable \
                     values elsewhere in a fixed `extern \"C\"` signature, or remove `#[blocking_on]`",
                )
            } else {
                (
                    "offload",
                    TypeErrorKind::OffloadSignature,
                    "use a fixed signature with copyable parameters and result, or remove \
                     `#[offload]`. The blocking pool needs its own copy of every argument \
                     because a cancelled caller resumes at once",
                )
            };
            for refusal in refusals {
                let mut error = TypeError::new(
                    diagnostic.clone(),
                    pending.span.clone(),
                    format!("`#[{attr}]` extern fn `{name}` {refusal}"),
                )
                .with_suggestion(help);
                error.source_module.clone_from(&pending.source_module);
                self.errors.push(error);
            }
        }
    }

    fn blocking_on_contract(
        &self,
        pending: &crate::check::types::PendingOffload,
        signature: &FnSig,
        arguments: &crate::check::types::BlockingOnArgs,
    ) -> Result<crate::extern_table::OffloadKind, String> {
        let (name, hook) = arguments.as_ref().map_err(|reason| (*reason).to_string())?;
        let mut matches = signature
            .param_names
            .iter()
            .enumerate()
            .filter(|(_, n)| *n == name);
        let parameter = matches
            .next()
            .filter(|_| matches.next().is_none())
            .ok_or_else(|| format!("must name exactly one parameter called `{name}`"))?
            .0;
        let handle = &signature.params[parameter];
        if !matches!(&handle.ty, Ty::Named { head: crate::TypeHead::Nominal(n), args }
            if args.is_empty() && self.opaque_type_ids.contains(&n.id) && self.registry.is_resource(n.id))
        {
            return Err(format!(
                "parameter `{name}` must be an `#[opaque] #[resource]` handle"
            ));
        }
        let interrupt = if let Some(hook) = hook {
            let mut candidates = self.source_extern_declarations.iter().filter(|entry| {
                entry.declaring_module == pending.source_module
                    && self.defs.name(entry.declaration).as_str() == hook
            });
            let invalid = || {
                format!(
                "requires a plain `extern \"C\"` interrupt `fn {hook}({name}: {})` returning unit",
                handle.ty.user_facing()
            )
            };
            let entry = candidates.next().ok_or_else(invalid)?;
            if !entry.plain_c || entry.symbol.is_empty() || candidates.next().is_some() {
                return Err(invalid());
            }
            let sig = self.fn_sigs.get(&entry.declaration).ok_or_else(invalid)?;
            if sig.variadic
                || sig.params.as_slice() != std::slice::from_ref(handle)
                || sig.return_type != Ty::Unit
            {
                return Err(invalid());
            }
            Some((entry.declaration, entry.symbol.clone()))
        } else {
            None
        };
        Ok(crate::extern_table::OffloadKind::BlockingOn {
            parameter,
            interrupt,
        })
    }

    /// Why the pool job cannot own a value of `ty`, if it cannot.
    fn offload_refusal(&self, ty: &Ty) -> Option<&'static str> {
        match self.caller_owned_part(ty, &mut Vec::new()) {
            Some(CallerOwned::Handle) => {
                return Some(
                    "is or holds an `#[opaque]` handle that its caller-side owner may release \
                     while the job runs",
                );
            }
            Some(CallerOwned::Pointer) => {
                return Some(
                    "is or holds a pointer into memory its caller-side owner may release while \
                     the job runs",
                );
            }
            None => {}
        }
        // The job's copy is released on a pool thread, possibly while the
        // caller still uses its own, so it must satisfy the predicate that
        // guards actor messages.
        if !self.type_is_send(ty) {
            return Some(
                "is not `Send`; the job's copy is used and released on a blocking-pool thread \
                 while its caller may still hold the original",
            );
        }
        let Ok(resolved) = ResolvedTy::from_ty(&ty.materialize_literal_defaults()) else {
            return Some("has no checked value class");
        };
        let declarations = self.class_declarations();
        let context = crate::value_class::ClassContext::new(&declarations);
        match crate::value_class::classify_ty(&resolved, &context) {
            Ok((_, crate::type_facts::CloneKind::None)) => {
                Some("has a single owner and cannot be copied into the job")
            }
            Ok(_) => None,
            Err(_) => Some("has no checked value class"),
        }
    }

    /// The memory a caller-side owner keeps inside a `ty` value: an
    /// `#[opaque]` handle, a raw pointer or a view, at any depth of its
    /// fields, payloads, elements and type arguments. A handle outranks a
    /// pointer so the report does not depend on member order.
    fn caller_owned_part(&self, ty: &Ty, seen: &mut Vec<crate::NominalId>) -> Option<CallerOwned> {
        match ty {
            Ty::Pointer { .. } | Ty::Borrow { .. } => Some(CallerOwned::Pointer),
            Ty::Tuple(items) => items
                .iter()
                .filter_map(|item| self.caller_owned_part(item, seen))
                .min(),
            Ty::Array(item, _) | Ty::Slice(item) => self.caller_owned_part(item, seen),
            Ty::Named { head, args } => {
                let mut found = args
                    .iter()
                    .filter_map(|arg| self.caller_owned_part(arg, seen))
                    .min();
                if let crate::TypeHead::Nominal(nominal) = head {
                    if self.opaque_type_ids.contains(&nominal.id) {
                        return Some(CallerOwned::Handle);
                    }
                    if !seen.contains(&nominal.id) {
                        seen.push(nominal.id);
                        if let Some(def) = self.type_def_view().of_ty(ty) {
                            let payloads =
                                def.variants.values().flat_map(|variant| match variant {
                                    VariantDef::Unit => Vec::new(),
                                    VariantDef::Tuple(items) => items.iter().collect(),
                                    VariantDef::Struct(fields) => {
                                        fields.iter().map(|(_, ty)| ty).collect()
                                    }
                                });
                            let members = def
                                .fields
                                .values()
                                .chain(payloads)
                                .filter_map(|member| self.caller_owned_part(member, seen))
                                .min();
                            found = found.into_iter().chain(members).min();
                        }
                    }
                }
                found
            }
            _ => None,
        }
    }

    /// Join generated owned-result contracts to exact source extern
    /// declarations and their consuming release declaration.
    ///
    /// The generated table is the only ownership authority. Source names
    /// participate only after the contract's qualified nominal proves the
    /// declaring module, so a root or foreign-module symbol collision cannot
    /// inherit a lifecycle.
    pub(in crate::check) fn derive_opaque_resource_candidate_graph(
        &self,
        fn_sigs: &crate::LayeredMap<crate::DefId, FnSig>,
    ) -> OpaqueResourceCandidateGraph {
        derive_opaque_resource_candidate_graph(
            &self.source_extern_declarations,
            fn_sigs,
            &self.module_import_bindings,
            &self.import_type_name_aliases,
            &self.impl_method_declaration_ids,
            crate::ffi_contracts::FFI_OWNERSHIP_CONTRACTS,
            &self.defs,
        )
    }

    #[cfg(test)]
    pub(in crate::check) fn derive_opaque_resource_candidate_graph_for_contracts(
        &self,
        fn_sigs: &crate::LayeredMap<crate::DefId, FnSig>,
        contracts: &[(&str, crate::ffi_contracts::ExternOwnershipContract)],
    ) -> OpaqueResourceCandidateGraph {
        derive_opaque_resource_candidate_graph(
            &self.source_extern_declarations,
            fn_sigs,
            &self.module_import_bindings,
            &self.import_type_name_aliases,
            &self.impl_method_declaration_ids,
            contracts,
            &self.defs,
        )
    }
}

fn blocking_on_arguments(
    block: &ExternBlock,
    function: &hew_parser::ast::ExternFnDecl,
) -> Option<crate::check::types::BlockingOnArgs> {
    let mut attrs = function
        .attributes
        .iter()
        .filter(|attr| attr.name == "blocking_on");
    let attr = attrs.next()?;
    Some(if block.abi != "C" {
        Err("requires the C ABI")
    } else if attrs.next().is_some() || function.attributes.iter().any(|a| a.name == "offload") {
        Err("must have only one blocking attribute")
    } else {
        match attr.args.as_slice() {
            [AttributeArg::Positional(name)] => Ok((name.clone(), None)),
            [AttributeArg::Positional(name), AttributeArg::KeyValue { key, value }]
                if key == "interrupt" =>
            {
                Ok((name.clone(), Some(value.clone())))
            }
            _ => Err("expects `#[blocking_on(param)]` or `#[blocking_on(param, interrupt: hook)]`"),
        }
    })
}

/// Memory inside an offload argument or result that its caller-side owner
/// keeps, in reporting precedence.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum CallerOwned {
    Handle,
    Pointer,
}
