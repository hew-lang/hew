#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use std::fmt::Write as _;

impl Checker {
    /// Reject a bare variant in expression position.
    ///
    /// The dotted spellings (`.Variant`, `Type.Variant`) are the language, so
    /// this is a hard error from v0.6.0. `replacement` is the spelling the
    /// fix-it names: the contextual `.Variant` where an expected type selects
    /// the enum, the owner-qualified `Type.Variant` where it does not.
    pub(super) fn report_bare_variant_expr(&mut self, name: &str, replacement: &str, span: &Span) {
        self.report_replaced_spelling(
            TypeErrorKind::BareVariantExpr,
            format!(
                "E_BARE_VARIANT_EXPR: bare variant `{name}` is not an expression; use `.{name}` when the surrounding type selects the enum, or qualify the variant with its type"
            ),
            format!("replace `{name}` with `{replacement}`"),
            span,
            Some((span.start..span.start + name.len(), replacement.to_string())),
        );
    }

    /// Reject a bare variant in pattern position.
    ///
    /// A pattern always has a scrutinee type, so the contextual `.Variant` is
    /// always available and is the only fix-it offered. A hard error from
    /// v0.6.0, on the same footing as the expression form.
    pub(super) fn report_bare_variant_pattern(&mut self, name: &str, span: &Span) {
        self.report_replaced_spelling(
            TypeErrorKind::BareVariantPattern,
            format!(
                "E_BARE_VARIANT_PATTERN: bare variant pattern `{name}` is not a pattern; use `.{name}` when the scrutinee type selects the enum, or qualify the variant with its type"
            ),
            format!("replace `{name}` with `.{name}`"),
            span,
            Some((span.start..span.start + name.len(), format!(".{name}"))),
        );
    }

    /// Report a spelling the language replaced, naming the replacement.
    fn report_replaced_spelling(
        &mut self,
        kind: TypeErrorKind,
        message: String,
        suggestion: String,
        span: &Span,
        replacement: Option<(Span, String)>,
    ) {
        let fixes = replacement
            .into_iter()
            .map(|(span, text)| {
                hew_parser::diagnostic::DiagnosticFix::replace(
                    format!("Replace with `{text}`"),
                    span,
                    text,
                    hew_parser::diagnostic::Applicability::MachineApplicable,
                )
            })
            .collect();
        self.errors.push(TypeError {
            fixes,
            severity: crate::error::Severity::Error,
            kind,
            span: span.clone(),
            message,
            notes: Vec::new(),
            suggestions: vec![suggestion],
            source_module: self.current_module.clone(),
        });
    }

    /// Reject a `gen fn` return-type annotation that spells the generator
    /// handle (`Generator<Y, R>`) instead of the yield type `Y`
    /// (HEW-SPEC-2026 §4.12). `gen fn f() -> Y` names the type of each
    /// `yield` operand; the compiler synthesizes the `Generator<Y, R>`
    /// handle wrapper itself, so a source annotation that spells the handle
    /// double-wraps it and every `yield` in the body then fails to unify
    /// against the (wrong) expected type — surfacing as a confusing type
    /// mismatch pointed at the first `yield` instead of the actual mistake
    /// at the annotation. This diagnostic fires at the annotation's span and
    /// recovers using the intended `Y`, so the body still checks sensibly.
    pub(super) fn report_gen_return_spelling(&mut self, declared: &Ty, yields: &Ty, span: &Span) {
        self.errors.push(TypeError { fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind: TypeErrorKind::GenReturnSpelling,
            span: span.clone(),
            message: format!(
                "E_GEN_RETURN_SPELLING: `gen fn` return type names the yield type, not the generator handle it produces; write `-> {yields}` instead of the `Generator<Y, R>` handle spelling"
            ),
            notes: Vec::new(),
            suggestions: vec![format!("replace `{declared}` with `{yields}`")],
            source_module: self.current_module.clone(),
        });
    }

    /// If `declared` (the raw, unwrapped return-type annotation of a `gen
    /// fn`) already spells `Generator<Y, R>`, report
    /// [`Self::report_gen_return_spelling`] (once per span — a function's
    /// signature is rebuilt by more than one registration pass, e.g. its own
    /// module's registration and an importer's, and both visit the same
    /// annotation) and return the recovered yield type `Y` in its place;
    /// otherwise return `declared` unchanged. Callers use the recovered type
    /// to continue building the function signature on every call, so the
    /// mis-spelling produces exactly one diagnostic but a correct signature
    /// on every registration pass.
    fn recover_gen_return_spelling(
        &mut self,
        is_generator: bool,
        declared: Ty,
        span: Option<&Span>,
    ) -> Ty {
        if !is_generator {
            return declared;
        }
        let Some((yields, _returns)) = declared.as_generator() else {
            return declared;
        };
        let yields = yields.clone();
        if let Some(span) = span {
            let span_key = SpanKey::in_module(span, self.current_module_idx);
            if self.reported_gen_return_spellings.insert(span_key) {
                self.report_gen_return_spelling(&declared, &yields, span);
            }
        }
        yields
    }

    /// A function declaration's final return type: `E_GEN_RETURN_SPELLING`
    /// recovery (see [`Self::recover_gen_return_spelling`]) followed by the
    /// generator wrap (`Generator<Y, R>`).
    /// `span` is the return-type annotation's span, if any.
    pub(super) fn wrap_fn_return_type(
        &mut self,
        fd: &FnDecl,
        declared_return: Ty,
        span: Option<&Span>,
        declaration: Option<crate::DefId>,
    ) -> Ty {
        let declared_return =
            self.recover_gen_return_spelling(fd.is_generator, declared_return, span);
        if fd.is_generator {
            let declaration = declaration.or_else(|| self.named_item_declaration(fd.name));
            if let Some(declaration) = declaration {
                let parameters = self.source_parameter_heads(
                    fd.type_params.as_deref().unwrap_or_default(),
                    &fd.fn_span,
                );
                self.inferred_generator_type(
                    crate::ty::EffectBody::Generator(declaration),
                    declared_return,
                    Ty::Unit,
                    &parameters,
                )
            } else {
                Ty::generator(declared_return, Ty::Unit)
            }
        } else {
            declared_return
        }
    }

    pub(super) fn inferred_generator_type(
        &self,
        body: crate::ty::EffectBody,
        yields: Ty,
        returns: Ty,
        parameters: &[crate::ParamHead],
    ) -> Ty {
        let mut arguments = BTreeMap::new();
        for ty in self.generic_ctx.iter().flat_map(HashMap::values) {
            if let Ty::Named {
                head: crate::TypeHead::Param(parameter),
                args,
            } = ty
            {
                if args.is_empty() {
                    arguments.insert(*parameter, ty.clone());
                }
            }
        }
        for parameter in parameters {
            arguments.insert(*parameter, Ty::param(*parameter));
        }
        Ty::Generator {
            yields: Box::new(yields),
            returns: Box::new(returns),
            producers: vec![crate::ty::GeneratorProducer {
                body,
                arguments: arguments.into_iter().collect(),
            }],
        }
    }

    /// Emit warnings for functions that are never called (dead code).
    /// Uses BFS reachability from main, actor handlers, underscore-prefixed
    /// functions and public library functions.
    pub(super) fn emit_dead_code_warnings(&mut self) {
        // A REPL fragment's helpers are routinely defined on one input and
        // called on a later one, so whole-program reachability would flag
        // them as dead. Suppress the lint for eval fragments.
        if self.repl_fragment {
            return;
        }

        let root_function_name = |path: &str| {
            let id = self.lookup_declaration(path)?;
            (self.defs.kind(id) == crate::DeclarationKind::Function
                && self.defs.module(id) == self.defs.root_module())
            .then(|| self.defs.name(id).as_str())
        };

        // A root without main is a library: its public entry points and their
        // transitive callees are reachable by consumers of this unit.
        let library_unit = !self
            .fn_def_spans
            .keys()
            .any(|name| root_function_name(name) == Some("main"));

        let mut reachable = HashSet::default();
        let mut queue = std::collections::VecDeque::new();

        for fn_name in self.fn_def_spans.keys() {
            let root_leaf = root_function_name(fn_name);
            if root_leaf == Some("main")
                || fn_name.contains("::")
                || fn_name.starts_with('_')
                || root_leaf.is_some_and(|leaf| leaf.starts_with('_'))
                || self.test_fn_names.contains(fn_name)
                || self
                    .lookup_declaration(fn_name)
                    .is_some_and(|id| self.c_abi.exports.contains_key(&id))
                || (library_unit
                    && root_leaf.is_some()
                    && self
                        .fn_visibility
                        .get(fn_name)
                        .is_some_and(|vis| vis.is_pub()))
            {
                reachable.insert(fn_name.clone());
                queue.push_back(fn_name.clone());
            }
        }

        for caller in self.call_graph.keys() {
            if caller.contains("::") && reachable.insert(caller.clone()) {
                queue.push_back(caller.clone());
            }
        }

        while let Some(caller) = queue.pop_front() {
            if let Some(callees) = self.call_graph.get(&caller) {
                for callee in callees {
                    if reachable.insert(callee.clone()) {
                        queue.push_back(callee.clone());
                    }
                }
            }
        }

        let mut findings: Vec<(Span, String, Option<String>, bool)> = Vec::new();
        for (fn_name, (def_span, stored_module)) in &self.fn_def_spans {
            // Only ROOT free functions are warned (module functions keep
            // their historical exemption); the finding renders the bare
            // source leaf, exactly as before root keys became canonical.
            let Some(leaf) = root_function_name(fn_name) else {
                continue;
            };
            if leaf == "main" || leaf.starts_with('_') || self.test_fn_names.contains(fn_name) {
                continue;
            }
            if reachable.contains(fn_name) {
                continue;
            }
            let is_pub = self
                .fn_visibility
                .get(fn_name)
                .is_some_and(|vis| vis.is_pub());
            findings.push((
                def_span.clone(),
                leaf.to_string(),
                stored_module.clone(),
                is_pub,
            ));
        }
        // `fn_def_spans` is a `HashMap`, so its iteration order is
        // unspecified and varies run to run. Sort findings by (span,
        // fn_name) so diagnostic emission order — and therefore the
        // rendered warning order a user sees — is deterministic.
        findings.sort_by(|(a_span, a_name, ..), (b_span, b_name, ..)| {
            (a_span.start, a_span.end, a_name).cmp(&(b_span.start, b_span.end, b_name))
        });

        // Route through the lint registry so `dead_code` is configurable
        // (`-A/-W/-D`) and suppressible (`// hew:allow(dead_code)`). The
        // collect-then-emit split releases the `&self.fn_def_spans` borrow
        // before the `&mut self` emit calls. Default level is `Warn`, so the
        // warning still appears exactly as before unless reconfigured.
        for (def_span, fn_name, stored_module, is_pub) in findings {
            // A misspelled call already suggested this function; it is the
            // call the programmer meant, not dead code.
            if self.suggested_by_error(&fn_name, &TypeErrorKind::UndefinedFunction) {
                continue;
            }
            // An unreferenced `pub fn` is dead only from THIS compilation
            // unit's point of view — it is public API another crate/module
            // may call. `_`-prefixing it would rename the public surface
            // (a breaking change) just to silence the lint. Point at the
            // suppression mechanisms instead; the lint itself still fires
            // (program-shaped packages should warn on truly dead pub code
            // until a package/library manifest distinguishes the two).
            let help = if is_pub {
                "if this is intentional, suppress with `-A dead_code` or \
                 `// hew:allow(dead_code)` — a pub fn's leading underscore \
                 would rename its public API"
                    .to_string()
            } else {
                format!("if this is intentional, prefix with underscore: `_{fn_name}`")
            };
            self.emit_main_pass_lint(
                LintId::DeadCode,
                &def_span,
                stored_module.as_deref(),
                format!("function `{fn_name}` is never called"),
                help,
            );
        }
    }

    /// Reject calls with no implementation on wasm32 before code generation.
    pub(super) fn reject_wasm_feature(&mut self, span: &Span, feature: WasmUnsupportedFeature) {
        if !(self.wasm_target
            || (self.sandbox_target && feature == WasmUnsupportedFeature::Distributed))
        {
            return;
        }
        if self.wasm_module_host && feature.module_host_supplies() {
            return;
        }
        let key = (SpanKey::in_module(span, self.current_module_idx), feature);
        if !self.wasm_reject_spans.insert(key) {
            return;
        }
        self.errors.push(TypeError {
            fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind: TypeErrorKind::PlatformLimitation,
            span: span.clone(),
            message: format!(
                "{} are not supported on {} — {}",
                feature.label(),
                if self.sandbox_target {
                    "the sandbox VM"
                } else {
                    "WASM32"
                },
                feature.reason()
            ),
            notes: vec![],
            suggestions: vec![
                "see docs/wasm-capability-matrix.md for the capability tier table".to_string(),
                "consider using basic actors (spawn/send/ask) which work on WASM".to_string(),
            ],
            source_module: self.current_module.clone(),
        });
    }

    /// Resolve a lexical module spelling through the current import binding and
    /// return the selected member's manifest-defined native-only capability,
    /// when it belongs to an exact shipped stdlib module. Exact member policy
    /// takes precedence over module policy when individual operations need
    /// more specific capability boundaries.
    ///
    /// Native-only module checks must not use a source spelling directly:
    /// `import std::net::websocket as ws` is the same module as `websocket`,
    /// while a user module named `websocket` must never inherit the standard
    /// library's Wasm restriction.  `canonical_std_module_sources` is the
    /// provenance boundary that distinguishes those cases.
    pub(super) fn wasm_native_only_function_feature(
        &self,
        surface_module: &str,
        function: &str,
    ) -> Option<WasmUnsupportedFeature> {
        let source_module = self.canonical_module_import_owner(Ident::new(surface_module));
        if !self.canonical_std_module_sources.contains(&source_module) {
            return None;
        }
        Self::wasm_native_member_feature(&source_module, function).or_else(|| {
            crate::NATIVE_ONLY_WASM_MODULE_REJECTIONS
                .iter()
                .find(|rejection| rejection.module == source_module)
                .map(|rejection| rejection.feature)
        })
    }

    /// The owner is a canonical standard-library module or receiver path.
    pub(super) fn wasm_native_member_feature(
        owner: &str,
        function: &str,
    ) -> Option<WasmUnsupportedFeature> {
        crate::NATIVE_ONLY_WASM_FUNCTION_REJECTIONS
            .iter()
            .find(|rejection| rejection.module == owner && rejection.function == function)
            .map(|rejection| rejection.feature)
    }

    pub(super) fn report_error(&mut self, kind: TypeErrorKind, span: &Span, message: String) {
        self.errors.push(TypeError {
            fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind,
            span: span.clone(),
            message,
            notes: vec![],
            suggestions: vec![],
            source_module: self.current_module.clone(),
        });
    }

    pub(super) fn report_error_with_note(
        &mut self,
        kind: TypeErrorKind,
        span: &Span,
        message: String,
        note_span: &Span,
        note: String,
    ) {
        self.errors.push(TypeError {
            fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind,
            span: span.clone(),
            message,
            notes: vec![(note_span.clone(), note, self.current_module.clone())],
            suggestions: vec![],
            source_module: self.current_module.clone(),
        });
    }

    pub(super) fn check_arity(
        &mut self,
        args: &[CallArg],
        expected: usize,
        context: &str,
        span: &Span,
    ) -> bool {
        if args.len() == expected {
            return true;
        }
        self.report_error(
            TypeErrorKind::ArityMismatch,
            span,
            format!(
                "{context} takes {} but {} {} supplied",
                crate::error::count_of(expected, "argument"),
                args.len(),
                crate::error::was_were(args.len())
            ),
        );
        false
    }

    pub(super) fn report_error_with_suggestions(
        &mut self,
        kind: TypeErrorKind,
        span: &Span,
        message: String,
        suggestions: Vec<String>,
    ) {
        self.report_error_with_suggestions_at(kind, span, None, message, suggestions);
    }

    pub(super) fn report_error_with_suggestions_at(
        &mut self,
        kind: TypeErrorKind,
        span: &Span,
        fix_span: Option<&Span>,
        message: String,
        suggestions: Vec<String>,
    ) {
        self.report_error_with_spelling_suggestions(
            kind,
            span,
            fix_span,
            message,
            suggestions,
            Vec::new(),
        );
    }

    /// Replacement spellings and additional human help are separate producer facts.
    pub(super) fn report_error_with_spelling_suggestions(
        &mut self,
        kind: TypeErrorKind,
        span: &Span,
        fix_span: Option<&Span>,
        message: String,
        suggestions: Vec<String>,
        help: Vec<String>,
    ) {
        // A spelling is a name or path; anything with a space is already a
        // sentence of help and is shown as written.
        let (spellings, prose): (Vec<String>, Vec<String>) = suggestions
            .into_iter()
            .partition(|suggestion| !suggestion.chars().any(char::is_whitespace));
        // Anchor a spelling error on its token, including when there is
        // no close replacement. The enclosing call or literal can span pages.
        let span = fix_span
            .filter(|token| !token.is_empty() && span.start <= token.start && token.end <= span.end)
            .unwrap_or(span);
        let fixes = fix_span
            .into_iter()
            .flat_map(|span| {
                spellings.iter().map(move |name| {
                    hew_parser::diagnostic::DiagnosticFix::replace(
                        format!("Replace with `{name}`"),
                        span.clone(),
                        name.clone(),
                        hew_parser::diagnostic::Applicability::MaybeIncorrect,
                    )
                })
            })
            .collect();
        let mut suggestions = spellings;
        suggestions.extend(prose);
        suggestions.extend(help);
        self.errors.push(TypeError {
            fixes,
            severity: crate::error::Severity::Error,
            kind,
            span: span.clone(),
            message,
            notes: vec![],
            suggestions,
            source_module: self.current_module.clone(),
        });
    }

    /// Check if a variable binding would shadow an existing variable.
    ///
    /// - **Same-scope rebinding**: hard error (variable already defined in this scope).
    /// - **Outer-scope shadowing of a synthetic binding** (e.g. actor field): hard error,
    ///   because bare field access requires unambiguous names.
    /// - **Outer-scope shadowing of a user-defined local variable**: warning, so the
    ///   programmer is informed but the program is not rejected.
    ///
    /// Bindings with an underscore prefix are always exempt, and so are
    /// for-loop induction variables — except when the name is an actor state
    /// field. A state field is bound for the whole actor body under its bare
    /// name, and `self.count` is that same binding spelled through the
    /// receiver, so a binder that takes the name splits one field into two
    /// storages: the write classifies as an actor field by name while the read
    /// resolves to the innermost binding, the loop variable. Every other binder
    /// kind already rejects that collision here; the induction variable is not
    /// special enough to be allowed to make a field ambiguous.
    pub(super) fn check_shadowing(&mut self, name: hew_parser::ast::Ident, span: &Span) {
        let ident = name;
        let name = ident.name.as_str();
        if name.starts_with('_') {
            return;
        }
        if self.in_for_binding && !self.current_actor_fields.iter().any(|f| f.name == name) {
            return;
        }

        // Same-scope rebinding: hard error, but only for user-visible bindings
        // (those with a source span). Synthetic bindings (def_span = None) are
        // pre-populated by the actor-forward-bind mechanism and are expected to
        // be overwritten by the real `define_with_span` call without an error.
        if let Some(Some(prev_span)) = self.env.find_in_current_scope(ident) {
            self.errors.push(TypeError {
                fixes: Vec::new(),
                severity: crate::error::Severity::Error,
                kind: TypeErrorKind::DuplicateDefinition,
                span: span.clone(),
                message: format!("variable `{name}` is already defined in this scope"),
                notes: vec![(
                    prev_span,
                    "previously defined here".to_string(),
                    self.current_module.clone(),
                )],
                suggestions: vec![format!(
                    "choose a different name, or prefix with underscore: `_{name}`"
                )],
                source_module: self.current_module.clone(),
            });
            return;
        }

        // Outer-scope shadowing — severity depends on what is being shadowed.
        if let Some(prev_span) = self.env.find_in_outer_scope(ident).or_else(|| {
            self.constant_declaration(ident)
                .filter(|id| self.defs.ident(*id) == ident)
                .map(|_| None)
        }) {
            match prev_span {
                None => {
                    // Synthetic binding (actor field): hard error — bare field access would
                    // be ambiguous if a local could shadow a field name.
                    self.errors.push(TypeError {
                        fixes: Vec::new(),
                        severity: crate::error::Severity::Error,
                        kind: TypeErrorKind::ForbiddenShadowing,
                        span: span.clone(),
                        message: format!("variable `{name}` shadows a binding in an outer scope"),
                        notes: vec![],
                        suggestions: vec![format!(
                            "choose a different name, or prefix with underscore: `_{name}`"
                        )],
                        source_module: self.current_module.clone(),
                    });
                }
                Some(prev) => {
                    // User-defined local variable in an outer scope: warning.
                    // Shadowing is confusing but not ambiguous in the same way as actor fields.
                    self.warnings.push(TypeError { fixes: Vec::new(),
                        severity: crate::error::Severity::Warning,
                        kind: TypeErrorKind::Shadowing,
                        span: span.clone(),
                        message: format!(
                            "variable `{name}` shadows a binding in an outer scope"
                        ),
                        notes: vec![(
                            prev,
                            "previously defined here".to_string(),
                            self.current_module.clone(),
                        )],
                        suggestions: vec![format!(
                            "consider a more descriptive name, or prefix with underscore to suppress: `_{name}`"
                        )],
                        source_module: self.current_module.clone(),
                    });
                }
            }
        }
    }

    /// Whether an error of `kind` offered `name` as the spelling the
    /// programmer meant.
    pub(super) fn suggested_by_error(&self, name: &str, kind: &TypeErrorKind) -> bool {
        self.errors.iter().any(|error| {
            error.kind == *kind
                && error
                    .suggestions
                    .iter()
                    .any(|suggestion| suggestion == name)
        })
    }

    /// Remember what the scope about to close declared, so a later use in the
    /// same body can point back to it.
    pub(super) fn note_closed_bindings(&mut self) {
        if self.is_stdlib_source {
            return;
        }
        let Some(body) = &self.effect_graph.current_body else {
            return;
        };
        for (name, id) in self.env.current_scope_bindings() {
            if let Some(span) = self
                .env
                .binding_by_id(id)
                .and_then(|binding| binding.shadow_span.as_ref())
            {
                self.diagnostic_sites
                    .closed_bindings
                    .insert((body.clone(), name), span.clone());
            }
        }
    }

    /// Pop the current scope and emit warnings for unused/unmutated bindings.
    pub(super) fn emit_scope_warnings(&mut self) {
        use crate::env::ScopeWarningKind;
        // Pop unconditionally so env scope state stays consistent, then decide
        // whether to surface the warnings: a REPL fragment's bindings are
        // intentionally carried across inputs, so one unused (or never-yet
        // reassigned) within a single accumulated fragment is expected, not a
        // defect. Suppress the per-binding lints for eval fragments.
        self.prepare_scope_close();
        let scope_warnings = self.env.pop_scope_with_warnings();
        self.report_refused_lent_uses();
        if self.repl_fragment || self.is_stdlib_source {
            return;
        }
        for w in scope_warnings {
            match w.kind {
                ScopeWarningKind::Unused => {
                    // A RAII handle (`#[resource]` / `#[linear]` / an owned
                    // stdlib handle) is bound for the express purpose of being
                    // dropped or consumed: the scope-exit drop IS the use, and
                    // an unconsumed linear binding already raises a hard
                    // MustConsume error. Nagging "prefix with `_`" here is a
                    // false positive, so suppress the unused-binding lint for it.
                    if self.is_raii_handle_ty(&w.ty) {
                        continue;
                    }
                    // A misspelled use already suggested this binding.
                    if self.suggested_by_error(&w.name, &TypeErrorKind::UndefinedVariable) {
                        continue;
                    }
                    // A binding whose type could not be decided already has
                    // an error at its initializer; that error is the one to fix.
                    if self.subst.resolve(&w.ty).contains_error() {
                        continue;
                    }
                    let interpolation = self
                        .diagnostic_sites
                        .interpolations
                        .remove(&(self.current_module.clone(), w.span.clone()));
                    let (fixes, help) = interpolation.map_or_else(
                        || {
                            (
                                binding_warning_fixes(&w),
                                format!("prefix with underscore: `_{}`", w.name),
                            )
                        },
                        |help| (Vec::new(), help),
                    );
                    self.warnings.push(TypeError {
                        fixes,
                        severity: crate::error::Severity::Warning,
                        kind: TypeErrorKind::UnusedVariable,
                        span: w.span,
                        message: format!("unused variable `{}`", w.name),
                        notes: vec![],
                        suggestions: vec![help],
                        source_module: self.current_module.clone(),
                    });
                }
                ScopeWarningKind::NeverMutated => {
                    self.warnings.push(TypeError {
                        fixes: binding_warning_fixes(&w),
                        severity: crate::error::Severity::Warning,
                        kind: TypeErrorKind::UnusedMut,
                        span: w.span,
                        message: format!(
                            "variable `{}` is declared mutable but never reassigned",
                            w.name
                        ),
                        notes: vec![],
                        suggestions: vec!["use `let` instead of `var`".to_string()],
                        source_module: self.current_module.clone(),
                    });
                }
                ScopeWarningKind::TaskOutlivesTimedSelect => {
                    let module = self.current_module.clone();
                    self.emit_main_pass_lint(
                        LintId::ForkOutlivesTimedSelect,
                        &w.span,
                        module.as_deref(),
                        format!(
                            "this timed `select` is the only wait on task `{}`: when the timer \
                             wins, the task keeps running and its scope waits for it to finish",
                            w.name
                        ),
                        "put the deadline on the work itself: `scope within <duration> { ... } \
                         handle failure { ... }` cancels it when the time is up"
                            .to_string(),
                    );
                }
                ScopeWarningKind::VarParamMutationLost => {
                    // A parameter the callee cannot copy is not mutable
                    // storage of its own: mutating it either writes through a
                    // shared handle the caller still sees, or is already a
                    // hard `E_OWN_MUTATE_BORROWED`. Only a parameter with an
                    // independent entry copy can lose its mutation, and an
                    // unresolved generic proves nothing either way.
                    if self
                        .parameter_clone_kind(&w.ty)
                        .is_none_or(|clone| clone == crate::type_facts::CloneKind::None)
                    {
                        continue;
                    }
                    let module = self.current_module.clone();
                    self.emit_main_pass_lint(
                        LintId::VarParamMutationLost,
                        &w.span,
                        module.as_deref(),
                        format!(
                            "mutation of `var` parameter `{}` is lost: a `var` parameter is the \
                             callee's own copy, so nothing outside this body can see the write",
                            w.name
                        ),
                        format!(
                            "return the updated value, or let the caller mutate its own binding; \
                             `_{}` if the private copy is deliberate",
                            w.name
                        ),
                    );
                }
            }
        }
    }

    /// Whether a binding of type `ty` is a RAII handle whose entire purpose is
    /// drop / consume — a `#[resource]` or `#[linear]` user type, or an owned
    /// stdlib/builtin handle (drop type / handle type). Used to suppress the
    /// unused-binding lint: such a binding is meaningful even when never read.
    fn is_raii_handle_ty(&self, ty: &Ty) -> bool {
        let Ty::Named { head, .. } = ty else {
            return false;
        };
        head.nominal()
            .is_some_and(|id| self.registry.is_resource(id))
            || head.nominal().is_some_and(|id| self.registry.is_linear(id))
            || self.registry.is_owned_handle(*head)
    }

    /// A variant carrying an uninhabited payload has no values, so no `match`
    /// needs an arm for it. `ActorError<Never>.Failed(Never)` is the case
    /// this exists for: an infallible handler's completion call can never
    /// report a declared failure.
    pub(super) fn variant_is_unconstructable(
        &self,
        shape: &super::patterns::VariantPayloadShape,
    ) -> bool {
        use super::patterns::VariantPayloadShape;
        match shape {
            VariantPayloadShape::Unit => false,
            VariantPayloadShape::Tuple(types) => types.iter().any(|ty| self.is_uninhabited(ty)),
            VariantPayloadShape::Struct(fields) => {
                fields.iter().any(|(_, ty)| self.is_uninhabited(ty))
            }
        }
    }

    /// A type with no values: `Never` itself, or any enum declared with no
    /// variants (`std.builtins.Never` is exactly that declaration).
    pub(super) fn is_uninhabited(&self, ty: &Ty) -> bool {
        match self.normalize_for_use(ty) {
            Ty::Never => true,
            ref resolved @ Ty::Named { head, .. } => {
                self.head_type_def(head).is_some_and(|definition| {
                    definition.kind == TypeDefKind::Enum
                        && definition.variants.is_empty()
                        && self.external_open_enum(resolved).is_none()
                        && !self.is_open_wire_enum(resolved)
                })
            }
            _ => false,
        }
    }

    /// A `match` must cover every value of its scrutinee: a fallthrough reaches
    /// no arm at all, so a missing shape is an error for every scrutinee type.
    /// `missing_match_shapes` is the one coverage authority.
    pub(super) fn check_exhaustiveness(
        &mut self,
        scrutinee_ty: &Ty,
        arms: &[MatchArm],
        span: &Span,
    ) {
        // An arm whose pattern was refused covers nothing anyone can name;
        // its own diagnostic says what to fix, and coverage over it would
        // only add a follow-on error.
        if arms
            .iter()
            .any(|arm| self.pattern_has_error(&arm.pattern.1))
        {
            return;
        }
        let scrutinee_ty = self.normalize_for_use(scrutinee_ty);
        // An unresolved or already-erroneous scrutinee has its own diagnostic;
        // coverage over it would only invent shapes.
        if matches!(scrutinee_ty, Ty::Error | Ty::Var(_)) {
            return;
        }
        self.warn_unreachable_arms(arms, &scrutinee_ty);
        let open = self.external_open_enum(&scrutinee_ty);
        let mut missing = self.missing_match_shapes(arms, &scrutinee_ty);
        if let Some(name) = &open {
            if !arms.last().is_some_and(|arm| {
                arm.guard.is_none() && matches!(arm.pattern.0, Pattern::Wildcard)
            }) {
                // A binding or an earlier wildcard covers the matrix but does
                // not make the required final fallback explicit.
                missing.retain(|shape| shape.pattern != "_");
                missing.push(super::exhaustiveness::MatchWitness {
                    display: format!("a final unguarded `_` arm for open enum `{name}`"),
                    pattern: "_".into(),
                });
            }
        }
        if !missing.is_empty() {
            self.error_non_exhaustive(
                span,
                &missing,
                open.as_deref(),
                arms.last().and_then(|arm| arm.append_separator),
            );
        }
    }

    /// Whether checking the pattern at `span` reported an error inside it.
    pub(super) fn pattern_has_error(&self, span: &Span) -> bool {
        self.errors.iter().any(|error| {
            error.source_module == self.current_module
                && error.span.start >= span.start
                && error.span.end <= span.end
        })
    }

    /// Emit a hard error for genuinely non-exhaustive enum-like matches (Option, Result,
    /// user enums, machines, bool).  These are fail-closed: missing variants are a
    /// correctness issue, not just a style suggestion.
    pub(super) fn error_non_exhaustive(
        &mut self,
        span: &Span,
        missing: &[super::exhaustiveness::MatchWitness],
        open: Option<&str>,
        append_separator: Option<usize>,
    ) {
        let detail = if missing.is_empty() {
            "missing some patterns".to_string()
        } else {
            format!(
                "missing {}",
                missing
                    .iter()
                    .map(|witness| witness.display.as_str())
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        };
        let mut error = TypeError::non_exhaustive_match_detail(
            span.clone(),
            crate::error::Severity::Error,
            detail,
        );
        let patterns = missing
            .iter()
            .map(|witness| witness.pattern.clone())
            .collect::<Vec<_>>();
        if let Some(position) = span.end.checked_sub(1) {
            let mut arms = String::new();
            for pattern in patterns {
                write!(
                    arms,
                    " {pattern} => {{ panic(\"TODO: handle missing case\"); }}"
                )
                .expect("writing to a String cannot fail");
            }
            let mut fix = hew_parser::diagnostic::DiagnosticFix::replace(
                "Add missing match arms",
                position..position,
                arms,
                hew_parser::diagnostic::Applicability::HasPlaceholders,
            );
            if let Some(separator) = append_separator {
                if separator == position {
                    fix.edits[0].new_text.insert(0, ',');
                } else {
                    fix.edits.push(hew_parser::diagnostic::TextEdit {
                        span: (separator..separator).into(),
                        new_text: ",".into(),
                    });
                }
            }
            error.fixes.push(fix);
        }
        let arms: Vec<String> = missing
            .iter()
            .map(|witness| format!("`{} => ...`", witness.pattern))
            .collect();
        if let Some(name) = open {
            error = error.with_suggestion(format!(
                "`{name}` is open outside its package. End the match with `_ => ...`"
            ));
        } else if let Some(help) = match arms.as_slice() {
            [] => None,
            [only] => Some(format!("add the arm {only}")),
            [rest @ .., last] => Some(format!("add the arms {} and {last}", rest.join(", "))),
        } {
            error = error.with_suggestion(help);
        }
        self.errors.push(error);
    }

    /// Collect the leaf patterns of every unguarded arm, flattening
    /// or-patterns. Guarded arms never contribute to exhaustiveness.
    pub(super) fn unguarded_leaf_patterns(arms: &[MatchArm]) -> Vec<&Pattern> {
        fn visit<'pattern>(pattern: &'pattern Pattern, out: &mut Vec<&'pattern Pattern>) {
            match pattern {
                Pattern::Or(alternatives) => {
                    for alternative in alternatives {
                        visit(&alternative.0, out);
                    }
                }
                _ => out.push(pattern),
            }
        }
        let mut leaves = Vec::new();
        for arm in arms {
            if arm.guard.is_some() {
                continue;
            }
            visit(&arm.pattern.0, &mut leaves);
        }
        leaves
    }
}

/// Keep binding edits at the declaration retained by the scope warning.
fn binding_warning_fixes(
    warning: &crate::env::ScopeWarning,
) -> Vec<hew_parser::diagnostic::DiagnosticFix> {
    use crate::env::ScopeWarningKind;
    use hew_parser::diagnostic::{Applicability, DiagnosticFix};
    let Some(declaration) = &warning.declaration else {
        return Vec::new();
    };
    let fix = match warning.kind {
        // A declaration-only rename can capture a different `_name` value.
        ScopeWarningKind::Unused => Some(DiagnosticFix::replace(
            "Prefix with `_`",
            declaration.name_span.clone(),
            format!("_{}", warning.name),
            Applicability::MaybeIncorrect,
        )),
        ScopeWarningKind::NeverMutated => declaration.keyword_span.clone().map(|span| {
            DiagnosticFix::replace(
                "Change `var` to `let`",
                span,
                "let",
                Applicability::MachineApplicable,
            )
        }),
        ScopeWarningKind::VarParamMutationLost | ScopeWarningKind::TaskOutlivesTimedSelect => None,
    };
    fix.into_iter().collect()
}
