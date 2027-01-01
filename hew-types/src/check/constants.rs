use rustc_hash::FxHashMap as HashMap;
use std::cell::OnceCell;
use std::collections::BTreeMap;

use hew_parser::ast::{ArrayElement, CallArg, ConstDecl, Expr, Ident, Span, Spanned};
use hew_parser::module::{FileSpanIndices, Module, ModulePath};

use super::const_eval::{eval_scalar_const_expr, ConstEvalError, ScalarFacts};
use super::scope::{Binding, Namespace, Resolution};
use super::Checker;
use crate::compile_time::{ConstantValue, TypedConstant};
use crate::error::TypeErrorKind;
use crate::{BuiltinType, DefId, ResolvedTy, SpanKey, Ty, TypeError};

/// The fields and variants of declared types, for one constant evaluation.
///
/// They come from a snapshot of every declaration in the program. Most operands
/// checked here aren't constant or name no declared type, so the snapshot is
/// only taken when a record or variant asks for it.
struct DeclaredTypes<'a> {
    checker: &'a Checker,
    service: OnceCell<crate::TypeFactService>,
}

impl<'a> DeclaredTypes<'a> {
    fn new(checker: &'a Checker) -> Self {
        Self {
            checker,
            service: OnceCell::new(),
        }
    }

    fn get(&self) -> &crate::TypeFactService {
        self.service.get_or_init(|| {
            crate::TypeFactService::new(self.checker.type_fact_context(), BTreeMap::new())
        })
    }
}

impl Checker {
    pub(super) fn check_constant_eligibility(&mut self, expression: &Spanned<Expr>) {
        struct Eligibility<'a> {
            checker: &'a Checker,
            failure: Option<(Span, &'static str)>,
        }
        impl super::NodeVisitor for Eligibility<'_> {
            fn visit_expr(&mut self, expr: &Expr, span: &Span) {
                let key = super::SpanKey::in_module(span, self.checker.current_module_idx);
                if self.failure.is_some() || self.checker.compile_time_values.contains_key(&key) {
                    return;
                }
                let ty = self
                    .checker
                    .expr_types
                    .get(&key)
                    .map(|ty| self.checker.subst.resolve(ty));
                if matches!(ty, Some(Ty::Error)) {
                    return;
                }
                let callable = matches!(
                    ty,
                    Some(Ty::Function { .. } | Ty::Closure { .. } | Ty::GenericCallable { .. })
                );
                let construct = if callable
                    && matches!(expr, Expr::Ident(_) | Expr::FieldAccess { .. })
                    && !self.checker.constant_constructor(expr, span)
                {
                    Some("a function value")
                } else if self.checker.arithmetic_dispatch.contains_key(&key) {
                    Some("a user-defined arithmetic call")
                } else if self.checker.user_comparison_dispatch.contains_key(&key) {
                    Some("a user-defined comparison call")
                } else if self.checker.constant_non_scalar_comparison(expr) {
                    Some("a non-scalar comparison")
                } else if self
                    .checker
                    .indexed_place_operations
                    .get(&key)
                    .is_some_and(|index| *index == crate::WritableIndex::Map)
                {
                    Some("a map lookup invoking Hash and Eq methods")
                } else if matches!(expr, Expr::Index { .. })
                    && self.checker.method_call_rewrites.contains_key(&key)
                {
                    Some("an Index method call")
                } else {
                    match expr {
                        Expr::Literal(_)
                        | Expr::Ident(_)
                        | Expr::ContextVariant(_)
                        | Expr::Tuple(_)
                        | Expr::Array(_)
                        | Expr::ArrayRepeat { .. }
                        | Expr::MapLiteral { .. }
                        | Expr::StructInit { .. }
                        | Expr::RecordInitSuffix { .. }
                        | Expr::ByteStringLiteral(_)
                        | Expr::ByteArrayLiteral(_)
                        | Expr::FieldAccess { .. }
                        | Expr::Index { .. }
                        | Expr::Unary { .. }
                        | Expr::Binary { .. } => None,
                        Expr::Call { .. }
                        | Expr::MethodCall { .. }
                        | Expr::GenericApplySuffix { .. }
                            if self.checker.constant_constructor(expr, span) =>
                        {
                            None
                        }
                        Expr::Call { .. } | Expr::MethodCall { .. } => {
                            Some("an ordinary function call")
                        }
                        Expr::Cast { .. } => Some("a runtime cast"),
                        Expr::If { .. }
                        | Expr::IfLet { .. }
                        | Expr::Match { .. }
                        | Expr::With { .. }
                        | Expr::Block(_) => Some("runtime control flow"),
                        Expr::Lambda { .. } | Expr::GenBlock { .. } => Some("a callable body"),
                        _ => Some("an expression requiring runtime evaluation"),
                    }
                };
                if let Some(construct) = construct {
                    self.failure = Some((span.clone(), construct));
                }
            }
        }
        let mut eligibility = Eligibility {
            checker: self,
            failure: None,
        };
        super::walk_expr(&expression.0, &expression.1, &mut eligibility);
        if let Some((span, construct)) = eligibility.failure {
            self.report_error_with_suggestions(crate::error::TypeErrorKind::ConstInitializer, &span,
                format!("constant initializer contains {construct}; constants use literal structure, scalar operators and constant references"),
                vec!["compute this value in a function with `let` or `var` instead".to_string()]);
        }
    }

    /// Whether the call at `span` builds a type with unnamed fields.
    fn constructs_record(&self, span: &Span) -> bool {
        matches!(
            self.direct_call_targets
                .get(&SpanKey::in_module(span, self.current_module_idx)),
            Some(super::dispatch::CallTarget::RecordConstructor(_))
        )
    }

    fn constant_constructor(&self, expr: &Expr, span: &Span) -> bool {
        if self.is_construct_call(span)
            || self.constructs_record(span)
            || self
                .variant_constructor_plans
                .contains_key(&super::SpanKey::in_module(span, self.current_module_idx))
        {
            return true;
        }
        let (target, target_span) = match expr {
            Expr::Call { function, .. } => (&function.0, &function.1),
            Expr::GenericApplySuffix { target, .. } => (&target.0, &target.1),
            _ => (expr, span),
        };
        let resolution_span = match target {
            Expr::FieldAccess { field, .. } => &field.1,
            Expr::MethodCall { method, .. } => &method.1,
            Expr::ContextVariant(context) => &context.name_span,
            _ => target_span,
        };
        matches!(
            self.scopes.resolutions().get(&super::SpanKey::in_module(
                resolution_span,
                self.current_module_idx
            )),
            Some(Resolution::Variant(..))
        )
    }

    fn constant_non_scalar_comparison(&self, expr: &Expr) -> bool {
        use hew_parser::ast::BinaryOp;
        let Some((
            left,
            BinaryOp::Equal
            | BinaryOp::NotEqual
            | BinaryOp::Less
            | BinaryOp::LessEqual
            | BinaryOp::Greater
            | BinaryOp::GreaterEqual,
            _,
        )) = expr.binary_last()
        else {
            return false;
        };
        self.expr_types
            .get(&super::SpanKey::in_module(left, self.current_module_idx))
            .map(|ty| self.normalize_for_use(ty))
            .is_some_and(|ty| {
                !ty.is_numeric()
                    && !matches!(
                        ty,
                        Ty::Bool
                            | Ty::Char
                            | Ty::Unit
                            | Ty::Duration
                            | Ty::String
                            | Ty::Bytes
                            | Ty::Error
                    )
            })
    }

    pub(super) fn register_source_constant(
        &mut self,
        owner: Option<&str>,
        declaration: &ConstDecl,
        ty: Ty,
    ) {
        let module = owner
            .and_then(|owner| self.defs.module_for_path(owner))
            .or_else(|| self.defs.root_module());
        let Some(Binding::Const(id)) = module.and_then(|module| {
            self.scopes
                .item(self.scopes.namespace_of(module), declaration.name)
        }) else {
            return;
        };
        self.source_constants.entry(id).or_insert(ty);
    }

    pub(super) fn constant_declaration(&self, name: Ident) -> Option<DefId> {
        let site = self.scope_site()?;
        match self.scopes.value_head(&self.env, site, name)? {
            Resolution::Def(id) if self.defs.kind(id) == crate::DeclarationKind::Const => Some(id),
            _ => None,
        }
    }

    pub(super) fn constant_type(&self, name: Ident) -> Option<Ty> {
        let id = self.constant_declaration(name)?;
        self.source_constants.get(&id).cloned()
    }

    /// Collect and evaluate all `const` declarations in an imported module in
    /// dependency order before any supervisor or function body runs.
    pub(super) fn check_module_constants(
        &mut self,
        mod_id: &ModulePath,
        module: &Module,
        span_indices: &FileSpanIndices,
    ) {
        let dotted = mod_id.dotted();
        let assembler = module
            .source_paths
            .first()
            .and_then(|source| self.defs.module_for_source(source))
            .or_else(|| self.defs.module_for_path(&dotted));
        let base_idx = span_indices.module_base(mod_id).unwrap_or_default();

        let saved_idx = self.current_module_idx;
        let saved_source = self.current_item_source.take();
        let saved_ordinal = self.current_item_ordinal;

        let mut order = Vec::new();
        let mut entries: HashMap<DefId, ModuleConstEntry<'_>> = HashMap::default();
        for (item_idx, (item, span)) in module.items.iter().enumerate() {
            let hew_parser::ast::Item::Const(decl) = item else {
                continue;
            };
            let item_source = self
                .module_item_sources
                .get(&dotted)
                .and_then(|sources| sources.get(item_idx))
                .or_else(|| module.source_paths.first())
                .cloned();
            let module_idx = span_indices
                .item_index(mod_id, item_idx)
                .unwrap_or(base_idx);
            let occurrence_module = item_source
                .as_ref()
                .and_then(|source| self.defs.module_for_source(source))
                .or(assembler);
            let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                occurrence_module,
                span,
                item_idx,
                crate::DeclarationKind::Const,
                0,
            );
            self.current_module_idx = module_idx;
            self.current_item_source.clone_from(&item_source);
            self.current_item_ordinal = item_idx;
            let Some(def_id) = self
                .defs
                .declaration(occurrence)
                .or_else(|| self.constant_declaration(decl.name))
            else {
                continue;
            };
            let diagnostic_source = self
                .item_file_routing_token(Some(&dotted), item_source.as_ref())
                .unwrap_or_else(|| dotted.clone());
            order.push(def_id);
            entries.insert(
                def_id,
                ModuleConstEntry {
                    decl,
                    span: span.clone(),
                    item_idx,
                    module_idx,
                    item_source,
                    diagnostic_source: Some(diagnostic_source),
                    owner_module: Some(dotted.clone()),
                },
            );
        }

        for def_id in order {
            self.ensure_constant_evaluated(def_id, &entries);
        }

        self.current_module_idx = saved_idx;
        self.current_item_source = saved_source;
        self.current_item_ordinal = saved_ordinal;
    }

    /// Collect and evaluate all root `const` declarations in dependency order
    /// before any supervisor or function body runs.
    pub(super) fn check_root_constants(&mut self, program: &hew_parser::ast::Program) {
        let saved_idx = self.current_module_idx;
        let saved_source = self.current_item_source.take();
        let saved_ordinal = self.current_item_ordinal;
        let root_module = self.defs.root_module();

        let mut order = Vec::new();
        let mut entries: HashMap<DefId, ModuleConstEntry<'_>> = HashMap::default();
        for (item_idx, (item, span)) in program.items.iter().enumerate() {
            let hew_parser::ast::Item::Const(decl) = item else {
                continue;
            };
            let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                root_module,
                span,
                item_idx,
                crate::DeclarationKind::Const,
                0,
            );
            self.current_module_idx = 0;
            self.current_item_source = None;
            self.current_item_ordinal = item_idx;
            let Some(def_id) = self
                .defs
                .declaration(occurrence)
                .or_else(|| self.constant_declaration(decl.name))
            else {
                continue;
            };
            order.push(def_id);
            entries.insert(
                def_id,
                ModuleConstEntry {
                    decl,
                    span: span.clone(),
                    item_idx,
                    module_idx: 0,
                    item_source: None,
                    diagnostic_source: None,
                    owner_module: None,
                },
            );
        }

        for def_id in order {
            self.ensure_constant_evaluated(def_id, &entries);
        }

        self.current_module_idx = saved_idx;
        self.current_item_source = saved_source;
        self.current_item_ordinal = saved_ordinal;
    }

    fn ensure_constant_evaluated(
        &mut self,
        def_id: DefId,
        entries: &HashMap<DefId, ModuleConstEntry<'_>>,
    ) {
        if self.checked_constants.contains(&def_id) {
            return;
        }
        let Some(entry) = entries.get(&def_id) else {
            return;
        };

        let saved_idx = self.current_module_idx;
        let saved_source = self.current_item_source.clone();
        let saved_ordinal = self.current_item_ordinal;
        self.current_module_idx = entry.module_idx;
        self.current_item_source.clone_from(&entry.item_source);
        self.current_item_ordinal = entry.item_idx;

        self.evaluating_constants.push(def_id);
        let deps = self.collect_const_dependencies(&entry.decl.value);
        let mut dependency_failed = false;
        for &dep_id in &deps {
            if let Some(cycle_start) = self
                .evaluating_constants
                .iter()
                .position(|&active| active == dep_id)
            {
                let cycle: Vec<DefId> = self.evaluating_constants[cycle_start..].to_vec();
                let mut cycle_names: Vec<String> = cycle
                    .iter()
                    .map(|id| self.defs.name(*id).to_string())
                    .collect();
                cycle_names.push(self.defs.name(dep_id).to_string());
                let any_newly_failed = cycle.iter().any(|id| self.failed_constants.insert(*id));
                if any_newly_failed {
                    let head_entry = entries.get(&dep_id).unwrap_or(entry);
                    let mut error = TypeError::new(
                        TypeErrorKind::ConstInitializer,
                        head_entry.decl.value.1.clone(),
                        format!("cyclic constant initializer: {}", cycle_names.join(" -> ")),
                    );
                    error
                        .source_module
                        .clone_from(&head_entry.diagnostic_source);
                    self.errors.push(error);
                }
                dependency_failed = true;
                continue;
            }
            if entries.contains_key(&dep_id) && !self.checked_constants.contains(&dep_id) {
                self.ensure_constant_evaluated(dep_id, entries);
            }
            if self.failed_constants.contains(&dep_id) {
                dependency_failed = true;
            }
        }

        // Restore entry's module/file context before checking and evaluating it.
        self.current_module_idx = entry.module_idx;
        self.current_item_source.clone_from(&entry.item_source);
        self.current_item_ordinal = entry.item_idx;

        let err_before = self.errors.len();
        let warn_before = self.warnings.len();
        let already_failed = dependency_failed || self.failed_constants.contains(&def_id);
        self.check_and_evaluate_const(entry.decl, &entry.span, Some(def_id), deps, already_failed);
        if let Some(diagnostic_source) = &entry.diagnostic_source {
            for error in &mut self.errors[err_before..] {
                if error
                    .source_module
                    .as_deref()
                    .is_none_or(|source| entry.owner_module.as_deref() == Some(source))
                {
                    error.source_module = Some(diagnostic_source.clone());
                }
            }
            for warning in &mut self.warnings[warn_before..] {
                if warning
                    .source_module
                    .as_deref()
                    .is_none_or(|source| entry.owner_module.as_deref() == Some(source))
                {
                    warning.source_module = Some(diagnostic_source.clone());
                }
            }
        }
        self.evaluating_constants.pop();

        self.current_module_idx = saved_idx;
        self.current_item_source = saved_source;
        self.current_item_ordinal = saved_ordinal;
    }

    fn collect_const_dependencies(&mut self, expr: &Spanned<Expr>) -> Vec<DefId> {
        struct DepVisitor<'a> {
            checker: &'a mut Checker,
            deps: Vec<DefId>,
        }
        impl super::NodeVisitor for DepVisitor<'_> {
            fn visit_expr(&mut self, expr: &Expr, _span: &Span) {
                match expr {
                    Expr::Ident(name) => {
                        if let Some(id) = self.checker.constant_declaration(*name) {
                            if !self.deps.contains(&id) {
                                self.deps.push(id);
                            }
                        }
                    }
                    Expr::FieldAccess { object, field } => {
                        if let Some(mut path) =
                            super::nominal_identity::value_path(&object.0, &object.1)
                        {
                            if let Some(site) = self.checker.scope_site() {
                                let site = super::scope::ScopeSite {
                                    publish: false,
                                    ..site
                                };
                                path.push(field.clone());
                                if let Ok(Resolution::Def(id)) = self.checker.scopes.resolve(
                                    &self.checker.env,
                                    site,
                                    Namespace::Value,
                                    &path,
                                ) {
                                    if self.checker.defs.kind(id) == crate::DeclarationKind::Const
                                        && !self.deps.contains(&id)
                                    {
                                        self.deps.push(id);
                                    }
                                }
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
        let mut visitor = DepVisitor {
            checker: self,
            deps: Vec::new(),
        };
        super::walk_expr(&expr.0, &expr.1, &mut visitor);
        visitor.deps
    }

    pub(super) fn check_and_evaluate_const(
        &mut self,
        cd: &ConstDecl,
        span: &Span,
        def_id: Option<DefId>,
        dependencies: Vec<DefId>,
        skip_eval: bool,
    ) {
        if self.reject_protected_prelude_declaration(cd.name.name.as_str(), span) {
            if let Some(id) = def_id {
                self.failed_constants.insert(id);
                self.checked_constants.insert(id);
            }
            return;
        }
        let err_before = self.errors.len();
        let expected =
            self.resolve_annotation_with_holes(&cd.ty, format!("constant `{}`", cd.name));
        if self.check_metadata_constant(cd, def_id, &expected) {
            return;
        }
        self.check_against(&cd.value.0, &cd.value.1, &expected);
        self.check_constant_eligibility(&cd.value);
        self.settle_literal_constraints();

        // Default the literal widths after the initializer has constrained them.
        let sealed = self.subst.resolve(&expected).materialize_literal_defaults();
        let def_id = def_id.or_else(|| self.constant_declaration(cd.name));
        if let Some(id) = def_id {
            self.source_constants.insert(id, sealed.clone());
            self.checked_constants.insert(id);
        }
        self.record_root_value_binding(cd.name.name.as_str());

        if skip_eval {
            if let Some(id) = def_id {
                self.failed_constants.insert(id);
            }
            return;
        }
        let has_errors = self.errors.len() > err_before;
        if let Some(id) = def_id {
            // Uses can constrain a constant's type, for example Option.None.
            // Keep the type open and finish its value and dependants in order.
            if sealed.has_inference_var()
                || dependencies
                    .iter()
                    .any(|dep| self.deferred_constants.contains_key(dep))
            {
                self.deferred_constants.insert(
                    id,
                    DeferredConstant {
                        dependencies,
                        initializer: cd.value.clone(),
                        module_idx: self.current_module_idx,
                        source_module: self.current_diagnostic_source_module(),
                        has_errors,
                    },
                );
                return;
            }
        }
        self.evaluate_constant(def_id, &cd.value, &sealed, has_errors);
    }

    pub(super) fn finish_deferred_constants(&mut self) {
        let saved_idx = self.current_module_idx;
        let saved_module = self.current_module.take();
        for (id, pending) in std::mem::take(&mut self.deferred_constants) {
            if pending
                .dependencies
                .iter()
                .any(|dep| self.failed_constants.contains(dep))
            {
                self.failed_constants.insert(id);
                continue;
            }
            self.current_module_idx = pending.module_idx;
            self.current_module = pending.source_module;
            let sealed = self
                .subst
                .resolve(&self.source_constants[&id])
                .materialize_literal_defaults();
            self.source_constants.insert(id, sealed.clone());
            self.evaluate_constant(Some(id), &pending.initializer, &sealed, pending.has_errors);
        }
        self.current_module_idx = saved_idx;
        self.current_module = saved_module;
    }

    fn evaluate_constant(
        &mut self,
        def_id: Option<DefId>,
        initializer: &Spanned<Expr>,
        sealed: &Ty,
        has_errors: bool,
    ) {
        let Ok(resolved) = ResolvedTy::from_ty(sealed) else {
            if let Some(id) = def_id {
                self.failed_constants.insert(id);
            }
            return;
        };

        let evaluated =
            self.eval_checked_const_expr(&DeclaredTypes::new(self), initializer, &resolved);
        match evaluated {
            Ok(value) => {
                if let Some(id) = def_id {
                    if has_errors {
                        self.failed_constants.insert(id);
                    } else {
                        self.typed_constants.insert(
                            id,
                            TypedConstant {
                                ty: resolved,
                                value,
                            },
                        );
                    }
                }
            }
            Err(error) => {
                if let Some(id) = def_id {
                    self.failed_constants.insert(id);
                }
                if has_errors
                    && matches!(
                        error,
                        ConstEvalError::NotConstant | ConstEvalError::UnknownConst(_)
                    )
                {
                    return;
                }
                let message = match error {
                    ConstEvalError::ArithmeticOverflow => format!(
                        "constant initializer arithmetic overflows declared type `{}`",
                        resolved.user_facing()
                    ),
                    ConstEvalError::DivisionByZero => {
                        "constant initializer divides by zero".to_string()
                    }
                    ConstEvalError::ShiftOutOfRange => {
                        "constant initializer shifts by a negative count or by at least the operand's width"
                            .to_string()
                    }
                    ConstEvalError::OutOfRange => format!(
                        "constant initializer value does not fit in declared type `{}`",
                        resolved.user_facing()
                    ),
                    ConstEvalError::UnknownConst(name) => {
                        format!("constant reference `{name}` could not be evaluated")
                    }
                    ConstEvalError::NotConstant => {
                        "constant initializer could not be evaluated at compile time".to_string()
                    }
                };
                self.report_error(TypeErrorKind::ConstInitializer, &initializer.1, message);
            }
        }
    }

    pub(super) fn eval_checked_scalar_const_expr(
        &self,
        expr: &Spanned<Expr>,
        expected: &ResolvedTy,
    ) -> Result<ConstantValue, ConstEvalError> {
        self.eval_checked_scalar_const_expr_in_module(expr, expected, self.current_module_idx)
    }

    pub(super) fn eval_checked_scalar_const_expr_in_module(
        &self,
        expr: &Spanned<Expr>,
        expected: &ResolvedTy,
        module_idx: u32,
    ) -> Result<ConstantValue, ConstEvalError> {
        self.eval_checked_const_expr_in_module(
            &DeclaredTypes::new(self),
            expr,
            expected,
            module_idx,
        )
    }

    pub(super) fn eval_const_int_in_module(
        &self,
        expr: &Spanned<Expr>,
        module_idx: u32,
    ) -> Option<i128> {
        let expected = self
            .checked_resolved_const_expr_ty_in_module(&expr.1, module_idx)
            .filter(ResolvedTy::is_integer)
            .unwrap_or(ResolvedTy::I64);
        match self.eval_checked_scalar_const_expr_in_module(expr, &expected, module_idx) {
            Ok(ConstantValue::Integer(value)) => Some(value),
            _ => None,
        }
    }

    fn checked_resolved_const_expr_ty_in_module(
        &self,
        span: &Span,
        module_idx: u32,
    ) -> Option<ResolvedTy> {
        let key = SpanKey::in_module(span, module_idx);
        let ty = self
            .numeric_operand_coercions
            .get(&key)
            .or_else(|| self.expr_types.get(&key))?;
        let ty = self.normalize_for_use(ty);
        ResolvedTy::from_ty(&ty).ok()
    }

    fn checked_resolved_const_expr_ty(&self, span: &Span) -> Option<ResolvedTy> {
        self.checked_resolved_const_expr_ty_in_module(span, self.current_module_idx)
    }

    fn checked_const_at_in_module(
        &self,
        span: &Span,
        expr: Option<&Expr>,
        module_idx: u32,
    ) -> Option<ConstantValue> {
        let key = SpanKey::in_module(span, module_idx);
        if let Some(value) = self.compile_time_values.get(&key) {
            return Some(value.clone());
        }
        let resolution = self.scopes.resolutions().get(&key).or_else(|| {
            if let Some(Expr::FieldAccess { field, .. }) = expr {
                let field_key = SpanKey::in_module(&field.1, module_idx);
                self.scopes.resolutions().get(&field_key)
            } else {
                None
            }
        })?;
        let Resolution::Def(id) = resolution else {
            return None;
        };
        if self.defs.kind(*id) != crate::DeclarationKind::Const {
            return None;
        }
        self.typed_constants.get(id).map(|c| c.value.clone())
    }

    fn eval_checked_const_expr(
        &self,
        facts: &DeclaredTypes<'_>,
        expr: &Spanned<Expr>,
        declared_ty: &ResolvedTy,
    ) -> Result<ConstantValue, ConstEvalError> {
        self.eval_checked_const_expr_in_module(facts, expr, declared_ty, self.current_module_idx)
    }

    fn eval_checked_const_expr_in_module(
        &self,
        facts: &DeclaredTypes<'_>,
        expr: &Spanned<Expr>,
        declared_ty: &ResolvedTy,
        module_idx: u32,
    ) -> Result<ConstantValue, ConstEvalError> {
        if let Some(value) = self.checked_const_at_in_module(&expr.1, Some(&expr.0), module_idx) {
            return Ok(value);
        }
        if let Some(value) = self.eval_aggregate_const_expr(facts, &expr.0, declared_ty, &expr.1)? {
            return Ok(value);
        }
        let mut nested_error: Option<ConstEvalError> = None;
        let result = eval_scalar_const_expr(
            expr,
            declared_ty,
            self.pointer_width(),
            &mut |span, sub_expr| {
                let ty = self.checked_resolved_const_expr_ty_in_module(span, module_idx);
                let key = SpanKey::in_module(span, module_idx);
                let own = self.expr_types.get(&key);
                let own =
                    own.and_then(|own| ResolvedTy::from_ty(&self.normalize_for_use(own)).ok());
                let value = self
                    .checked_const_at_in_module(span, sub_expr, module_idx)
                    .or_else(|| {
                        let expr_ref = sub_expr?;
                        let ty = ty.as_ref()?;
                        match self.eval_aggregate_const_expr(facts, expr_ref, ty, span) {
                            Ok(val) => val,
                            Err(err) => {
                                if nested_error.is_none() {
                                    nested_error = Some(err);
                                }
                                None
                            }
                        }
                    });
                ScalarFacts {
                    ty: own.or_else(|| ty.clone()),
                    converted: ty,
                    value,
                }
            },
        );
        match (result, nested_error) {
            (Ok(value), _) => Ok(value),
            (Err(_), Some(err)) | (Err(err), None) => Err(err),
        }
    }

    fn eval_typed_const_element(
        &self,
        facts: &DeclaredTypes<'_>,
        expr: &Spanned<Expr>,
        ty: &ResolvedTy,
    ) -> Result<TypedConstant, ConstEvalError> {
        Ok(TypedConstant {
            ty: ty.clone(),
            value: self.eval_checked_const_expr(facts, expr, ty)?,
        })
    }

    fn eval_aggregate_const_expr(
        &self,
        facts: &DeclaredTypes<'_>,
        expr: &Expr,
        ty: &ResolvedTy,
        span: &Span,
    ) -> Result<Option<ConstantValue>, ConstEvalError> {
        if let Some(value) = self.eval_variant_const(facts, expr, ty, span)? {
            return Ok(Some(value));
        }
        match expr {
            Expr::Tuple(elements) => {
                let ResolvedTy::Tuple(types) = ty else {
                    return Ok((elements.is_empty() && *ty == ResolvedTy::Unit)
                        .then_some(ConstantValue::Unit));
                };
                let mut values = Vec::with_capacity(elements.len());
                for (value, elem_ty) in elements.iter().zip(types) {
                    values.push(self.eval_typed_const_element(facts, value, elem_ty)?);
                }
                Ok(Some(ConstantValue::Tuple(values)))
            }
            Expr::Array(elements) => self.eval_const_array(facts, elements, ty),
            Expr::ArrayRepeat { value, count } => {
                let ResolvedTy::Array(element, length) = ty else {
                    return Ok(None);
                };
                let count_ty = self
                    .checked_resolved_const_expr_ty(&count.1)
                    .unwrap_or(ResolvedTy::I64);
                let ConstantValue::Integer(count_val) =
                    self.eval_checked_const_expr(facts, count, &count_ty)?
                else {
                    return Err(ConstEvalError::NotConstant);
                };
                if u64::try_from(count_val).ok() != Some(*length) {
                    return Err(ConstEvalError::OutOfRange);
                }
                let value = self.eval_typed_const_element(facts, value, element)?;
                let length = usize::try_from(*length).map_err(|_| ConstEvalError::OutOfRange)?;
                Ok(Some(ConstantValue::Array(vec![value; length])))
            }
            Expr::MapLiteral { entries } => {
                let Some((BuiltinType::HashMap, args)) =
                    crate::runtime_call::collection_type_arguments(ty)
                else {
                    return Ok(None);
                };
                let (key_ty, value_ty) = (args[0].clone(), args[1].clone());
                let mut evaluated = Vec::with_capacity(entries.len());
                for (key, value) in entries {
                    evaluated.push((
                        self.eval_typed_const_element(facts, key, &key_ty)?,
                        self.eval_typed_const_element(facts, value, &value_ty)?,
                    ));
                }
                Ok(Some(ConstantValue::Map(evaluated)))
            }
            Expr::StructInit { fields, base, .. } | Expr::RecordInitSuffix { fields, base, .. } => {
                let Ok((_, declared)) = facts.get().record_fields(ty) else {
                    return Ok(None);
                };
                let fields =
                    self.eval_named_const_fields(facts, &declared, fields, base.as_deref(), ty)?;
                Ok(fields.map(ConstantValue::Record))
            }
            Expr::Call { args, .. } | Expr::MethodCall { args, .. }
                if self.constructs_record(span) =>
            {
                let Ok((_, declared)) = facts.get().record_fields(ty) else {
                    return Ok(None);
                };
                if declared.len() != args.len() {
                    return Ok(None);
                }
                let mut fields = Vec::with_capacity(declared.len());
                for ((name, field_ty), arg) in declared.into_iter().zip(args) {
                    let value = self.eval_typed_const_element(facts, arg.expr(), &field_ty)?;
                    fields.push((name, value));
                }
                Ok(Some(ConstantValue::Record(fields)))
            }
            Expr::Block(block) if block.stmts.is_empty() => {
                if let Some(value) = &block.trailing_expr {
                    Ok(Some(self.eval_checked_const_expr(facts, value, ty)?))
                } else if *ty == ResolvedTy::Unit {
                    Ok(Some(ConstantValue::Unit))
                } else if matches!(
                    crate::runtime_call::collection_type_arguments(ty),
                    Some((BuiltinType::HashMap, _))
                ) {
                    Ok(Some(ConstantValue::Map(Vec::new())))
                } else {
                    Ok(None)
                }
            }
            _ => Ok(None),
        }
    }

    fn eval_const_array(
        &self,
        facts: &DeclaredTypes<'_>,
        elements: &[ArrayElement],
        ty: &ResolvedTy,
    ) -> Result<Option<ConstantValue>, ConstEvalError> {
        let (element_ty, fixed) = if let ResolvedTy::Array(element, _) = ty {
            ((**element).clone(), true)
        } else {
            let Some((BuiltinType::Vec, args)) = crate::runtime_call::collection_type_arguments(ty)
            else {
                return Ok(None);
            };
            (args[0].clone(), false)
        };
        let mut values = Vec::new();
        for element in elements {
            match element {
                ArrayElement::Value(value) => {
                    values.push(self.eval_typed_const_element(facts, value, &element_ty)?);
                }
                ArrayElement::Spread(value) => {
                    let Some(spread_ty) = self.checked_resolved_const_expr_ty(&value.1) else {
                        return Err(ConstEvalError::NotConstant);
                    };
                    match self.eval_checked_const_expr(facts, value, &spread_ty)? {
                        ConstantValue::Array(elements) | ConstantValue::Vector(elements) => {
                            values.extend(elements);
                        }
                        _ => return Err(ConstEvalError::NotConstant),
                    }
                }
            }
        }
        Ok(Some(if fixed {
            ConstantValue::Array(values)
        } else {
            ConstantValue::Vector(values)
        }))
    }

    fn eval_named_const_fields(
        &self,
        facts: &DeclaredTypes<'_>,
        declared: &[(String, ResolvedTy)],
        fields: &[(Ident, Spanned<Expr>)],
        base: Option<&Spanned<Expr>>,
        ty: &ResolvedTy,
    ) -> Result<Option<Vec<(String, TypedConstant)>>, ConstEvalError> {
        let inherited = match base {
            Some(base) => match self.eval_checked_const_expr(facts, base, ty)? {
                ConstantValue::Record(fields) | ConstantValue::Variant { fields, .. } => fields,
                _ => return Ok(None),
            },
            None => Vec::new(),
        };
        let mut out = Vec::with_capacity(declared.len());
        for (name, field_ty) in declared {
            let value = if let Some((_, value)) =
                fields.iter().find(|(field, _)| field.name.as_str() == name)
            {
                self.eval_typed_const_element(facts, value, field_ty)?
            } else {
                let Some((_, inherited_val)) = inherited.iter().find(|(field, _)| field == name)
                else {
                    return Ok(None);
                };
                inherited_val.clone()
            };
            out.push((name.clone(), value));
        }
        Ok(Some(out))
    }

    fn eval_variant_const(
        &self,
        facts: &DeclaredTypes<'_>,
        expr: &Expr,
        ty: &ResolvedTy,
        span: &Span,
    ) -> Result<Option<ConstantValue>, ConstEvalError> {
        let (target, target_span) = match expr {
            Expr::Call { function, .. } => (&function.0, &function.1),
            _ => (expr, span),
        };
        let ResolvedTy::Named { head, .. } = ty else {
            return Ok(None);
        };
        let resolution_span = match target {
            Expr::StructInit { path, .. } => match path.segments.last() {
                Some((_, s)) => s,
                None => return Ok(None),
            },
            Expr::FieldAccess { field, .. } => &field.1,
            Expr::MethodCall { method, .. } => &method.1,
            Expr::GenericApplySuffix { target, .. } => &target.1,
            Expr::ContextVariant(context) => &context.name_span,
            _ => target_span,
        };
        let key = SpanKey::in_module(resolution_span, self.current_module_idx);
        let fallback_key = SpanKey::in_module(span, self.current_module_idx);
        let index = match self
            .scopes
            .resolutions()
            .get(&key)
            .or_else(|| self.scopes.resolutions().get(&fallback_key))
        {
            Some(Resolution::Variant(owner, index)) if owner == head => {
                let Ok(idx) = usize::try_from(*index) else {
                    return Ok(None);
                };
                idx
            }
            _ => return Ok(None),
        };
        let Ok(variants) = facts.get().data_variants(ty) else {
            return Ok(None);
        };
        let Some(variant) = variants.get(index) else {
            return Ok(None);
        };
        let fields = match expr {
            Expr::Call { args, .. } | Expr::MethodCall { args, .. } => {
                if args.len() != variant.fields.len() {
                    return Ok(None);
                }
                let mut evaluated = Vec::with_capacity(variant.fields.len());
                for (i, (name, field_ty)) in variant.fields.iter().enumerate() {
                    let Some(arg) = args
                        .iter()
                        .find(|arg| arg.name().is_some_and(|label| label.name.as_str() == name))
                        .or_else(|| {
                            args.get(i)
                                .filter(|arg| matches!(arg, CallArg::Positional(_)))
                        })
                    else {
                        return Ok(None);
                    };
                    evaluated.push((
                        name.clone(),
                        self.eval_typed_const_element(facts, arg.expr(), field_ty)?,
                    ));
                }
                evaluated
            }
            Expr::StructInit { fields, base, .. } | Expr::RecordInitSuffix { fields, base, .. } => {
                let Some(fields) = self.eval_named_const_fields(
                    facts,
                    &variant.fields,
                    fields,
                    base.as_deref(),
                    ty,
                )?
                else {
                    return Ok(None);
                };
                fields
            }
            Expr::ContextVariant(context) => match &context.record {
                Some(record) => {
                    let Some(fields) = self.eval_named_const_fields(
                        facts,
                        &variant.fields,
                        &record.fields,
                        record.base.as_deref(),
                        ty,
                    )?
                    else {
                        return Ok(None);
                    };
                    fields
                }
                None if variant.fields.is_empty() => Vec::new(),
                None => return Ok(None),
            },
            _ if variant.fields.is_empty() => Vec::new(),
            _ => return Ok(None),
        };
        Ok(Some(ConstantValue::Variant { index, fields }))
    }

    pub(super) fn qualified_constant_type(
        &mut self,
        object: &Spanned<Expr>,
        field: &Spanned<Ident>,
        span: &Span,
    ) -> Option<Ty> {
        let path = super::nominal_identity::value_path(&object.0, &object.1)?;
        let site = self.scope_site()?;
        let mut path = path;
        path.push(field.clone());
        let Resolution::Def(id) = self
            .scopes
            .resolve(&self.env, site, Namespace::Value, &path)
            .ok()?
        else {
            return None;
        };
        let ty = self.source_constants.get(&id)?.clone();
        let visibility = self.defs.visibility(id);
        let accessor = self.scopes.contexts().def_module(path[0].0.ctx, site.file);
        let owner = self.defs.module(id);
        let permitted = match visibility {
            hew_parser::ast::Visibility::Pub => true,
            hew_parser::ast::Visibility::Private => owner == Some(accessor),
            hew_parser::ast::Visibility::Package => {
                owner.is_some_and(|owner| self.defs.same_package(owner, accessor))
            }
        };
        if !permitted {
            self.report_not_visible(id, span, self.current_module.clone().as_deref());
            return Some(Ty::Error);
        }
        Some(ty)
    }
}

struct ModuleConstEntry<'a> {
    decl: &'a ConstDecl,
    span: Span,
    item_idx: usize,
    module_idx: u32,
    item_source: Option<std::path::PathBuf>,
    diagnostic_source: Option<String>,
    owner_module: Option<String>,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredConstant {
    dependencies: Vec<DefId>,
    initializer: Spanned<Expr>,
    module_idx: u32,
    source_module: Option<String>,
    has_errors: bool,
}
