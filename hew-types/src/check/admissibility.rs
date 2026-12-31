use super::types::VecIterationMode;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::type_facts::CloneKind;
use crate::value_class::{ClassError, ValueClass};
use crate::BuiltinType;

/// States already expanded by one reachability query, including cycles.
#[derive(Default)]
pub(in crate::check) struct StructuralTypeWalk {
    pub(in crate::check) explored: HashSet<Ty>,
    pub(in crate::check) active: Vec<Ty>,
    demands: HashMap<StructuralDemand, HashMap<crate::NominalId, HashSet<usize>>>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(in crate::check) enum StructuralDemand {
    VectorCallable,
    CloneBlocker,
    RcPayload,
    ResourceHandle,
}

/// Compiler-owned containers whose type arguments describe stored contents.
pub(in crate::check) fn builtin_carries_handle_contents(builtin: BuiltinType) -> bool {
    matches!(
        builtin,
        BuiltinType::Option
            | BuiltinType::Result
            | BuiltinType::Vec
            | BuiltinType::HashSet
            | BuiltinType::HashMap
            | BuiltinType::Rc
            | BuiltinType::Weak
    )
}

impl StructuralTypeWalk {
    pub(in crate::check) fn growing(&self, ty: &Ty) -> bool {
        self.active
            .iter()
            .any(|ancestor| Self::grows_from(ancestor, ty))
    }

    pub(in crate::check) fn grows_from(ancestor: &Ty, ty: &Ty) -> bool {
        fn contains(outer: &Ty, inner: &Ty) -> bool {
            let mut pending = vec![outer];
            while let Some(ty) = pending.pop() {
                if ty == inner {
                    return true;
                }
                ty.for_each_child(&mut |child| pending.push(child));
            }
            false
        }
        let (
            Ty::Named { head, args },
            Ty::Named {
                head: previous,
                args: previous_args,
            },
        ) = (ty, ancestor)
        else {
            return false;
        };
        head == previous
            && args != previous_args
            && !previous_args.is_empty()
            && previous_args
                .iter()
                .all(|previous| args.iter().any(|arg| contains(arg, previous)))
            && args.iter().any(|arg| {
                previous_args
                    .iter()
                    .any(|previous| arg != previous && contains(arg, previous))
            })
    }

    pub(in crate::check) fn demanded_arguments(
        &mut self,
        checker: &Checker,
        ty: &Ty,
        demand: StructuralDemand,
    ) -> Vec<Ty> {
        let Ty::Named { head, args } = ty else {
            return Vec::new();
        };
        let Some(id) = head.nominal() else {
            return Vec::new();
        };
        let demands = self
            .demands
            .entry(demand)
            .or_insert_with(|| checker.structural_parameter_demands(demand));
        let mut selected: Vec<_> = demands.get(&id).into_iter().flatten().copied().collect();
        selected.sort_unstable();
        selected
            .into_iter()
            .filter_map(|index| args.get(index).cloned())
            .collect()
    }
}

#[derive(Default)]
struct RcTypeWalk {
    reach: StructuralTypeWalk,
    inline: HashSet<Ty>,
}

#[derive(Default)]
struct CopyLayoutWalk {
    completed: HashMap<Ty, Option<(usize, usize)>>,
    cycle_cuts: usize,
}

/// Why a copy-requiring operation cannot copy an element.
///
/// The two answers differ in who has to act: a concrete type with no copy
/// operation needs a different operation at the use site, while a type
/// parameter with no `Clone` bound needs the bound on the declaration.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum ElementCopyBlocker {
    /// A concrete type with no copy operation, already rendered with its class.
    Concrete(String),
    /// A type parameter carrying no `Clone` bound.
    UnboundedParam(String),
}

impl ElementCopyBlocker {
    /// The parameter name when the declaration is missing a `Clone` bound.
    pub(super) fn unbounded_param(&self) -> Option<&str> {
        match self {
            Self::UnboundedParam(name) => Some(name),
            Self::Concrete(_) => None,
        }
    }

    /// The rendered blocker for a concrete type with no copy operation.
    pub(super) fn concrete_text(&self) -> &str {
        match self {
            Self::Concrete(text) | Self::UnboundedParam(text) => text,
        }
    }
}

/// How one value class reads in a diagnostic, so a refusal names the rule that
/// produced it rather than the shape the checker happened to walk.
fn class_description(class: ValueClass) -> &'static str {
    match class {
        ValueClass::BitCopy => "a bit-copyable value",
        ValueClass::View => "a non-owning view",
        ValueClass::CowValue => "a heap value",
        ValueClass::PersistentShare => "a shared value",
        ValueClass::AffineHandle => "an affine foreign handle",
        ValueClass::AffineResource => "an affine resource",
        ValueClass::Linear => "a linear value that must be consumed",
    }
}

pub(crate) fn signature_contains_error_type(
    params: &[crate::CallableParameter<Ty>],
    ret: &Ty,
) -> bool {
    params
        .iter()
        .any(|parameter| ty_contains_error(&parameter.ty))
        || ty_contains_error(ret)
}

// ── Layout computation helpers (C-2c) ─────────────────────────────────────────

/// Return the compiler-owned fixed layout for a node identity aggregate.
#[must_use]
pub(crate) fn identity_aggregate_layout(ty: &Ty) -> Option<(usize, usize)> {
    match ty {
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::NodeId),
            ..
        } => Some((16, 8)),
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Location),
            ..
        } => Some((32, 8)),
        _ => None,
    }
}

/// Round `offset` up to the next multiple of `align`.
///
/// `align` must be a power of two or 1.  Wrapping arithmetic is used so
/// overflow stays defined; callers that need overflow protection should
/// check the result against a known maximum.
fn align_up(offset: usize, align: usize) -> usize {
    if align <= 1 {
        return offset;
    }
    // align is a power of two (ensured by callers), so this is branch-free.
    (offset.wrapping_add(align - 1)) & !(align - 1)
}

/// Return `(size, align)` for a single Copy-eligible primitive or nested record.
///
/// Returns `None` for types that do not have a fixed Copy layout.
/// The function is conservative and returns `None` for everything else.
pub(crate) fn primitive_copy_layout(ty: &Ty, types: TypeDefView<'_>) -> Option<(usize, usize)> {
    primitive_copy_layout_on_path(
        ty,
        types,
        &mut HashSet::default(),
        &mut CopyLayoutWalk::default(),
    )
}

/// `primitive_copy_layout` with the currently-expanded record declarations.
///
/// The key is the resolved declaration name rather than `Ty`'s display
/// spelling: recursive generics can revisit one declaration with ever-growing
/// arguments, and imported uses can spell a declaration with a module prefix.
/// Either way, a repeated nominal is an inline recursive layout and has no
/// finite Copy size.
fn primitive_copy_layout_on_path(
    ty: &Ty,
    types: TypeDefView<'_>,
    visiting: &mut HashSet<String>,
    walk: &mut CopyLayoutWalk,
) -> Option<(usize, usize)> {
    if let Some(layout) = walk.completed.get(ty) {
        return *layout;
    }
    let cycle_cuts = walk.cycle_cuts;
    let layout = (|| {
        if let Some(layout) = identity_aggregate_layout(ty) {
            return Some(layout);
        }
        match ty {
            Ty::Bool | Ty::I8 | Ty::U8 => Some((1, 1)),
            Ty::I16 | Ty::U16 => Some((2, 2)),
            Ty::I32 | Ty::U32 | Ty::Char | Ty::F32 => Some((4, 4)),
            Ty::I64 | Ty::U64 | Ty::Duration | Ty::F64 => Some((8, 8)),
            Ty::Array(elem, count) => {
                let (elem_size, elem_align) =
                    primitive_copy_layout_on_path(elem, types, visiting, walk)?;
                let count = usize::try_from(*count).ok()?;
                Some((elem_size.checked_mul(count)?, elem_align))
            }
            Ty::Named { head, args } => {
                let type_def = types.of(*head)?;
                let visit_key = type_def.name.clone();
                if !visiting.insert(visit_key.clone()) {
                    walk.cycle_cuts += 1;
                    return None;
                }
                let layout = if args.is_empty() {
                    compute_copy_record_layout_on_path(type_def, types, visiting, walk)
                } else {
                    if type_def.type_params.len() != args.len() {
                        visiting.remove(&visit_key);
                        return None;
                    }
                    compute_copy_record_layout_with_args_on_path(
                        type_def, args, types, visiting, walk,
                    )
                };
                visiting.remove(&visit_key);
                layout
            }
            _ => None,
        }
    })();
    if walk.cycle_cuts == cycle_cuts {
        walk.completed.insert(ty.clone(), layout);
    }
    layout
}

/// Compute a field layout while retaining the origin of direct type-parameter
/// members. A supplied type argument is already a finite concrete payload, so
/// it starts a fresh layout path (`Wrap<Wrap<i64>>` is not self-recursive). A
/// definition-level edge such as `Wrap<T> { next: Wrap<Wrap<T>> }` stays on
/// the active path and therefore still fails closed.
fn primitive_copy_layout_member_on_path(
    ty: &Ty,
    type_def: &TypeDef,
    type_args: &[Ty],
    types: TypeDefView<'_>,
    visiting: &mut HashSet<String>,
    walk: &mut CopyLayoutWalk,
) -> Option<(usize, usize)> {
    match ty {
        Ty::Named {
            head: crate::TypeHead::Param(param),
            args,
        } if args.is_empty() => {
            let type_param_index = type_def
                .type_params
                .iter()
                .position(|declared| declared == param)?;
            let type_arg = type_args.get(type_param_index)?;
            // A fresh parameter path is needed for finite Wrap<Wrap<i64>>,
            // but must not erase a declaration cycle through that parameter.
            // Reuse the checker termination proof before restarting the walk;
            // it also refuses cycles with growing generic arguments.
            let resolved_arg = ResolvedTy::from_ty(type_arg).ok()?;
            if !declaration_walk_terminates(&resolved_arg, types) {
                return None;
            }
            primitive_copy_layout_on_path(type_arg, types, &mut HashSet::default(), walk)
        }
        Ty::Array(elem, count) => {
            let (elem_size, elem_align) = primitive_copy_layout_member_on_path(
                elem, type_def, type_args, types, visiting, walk,
            )?;
            let count = usize::try_from(*count).ok()?;
            Some((elem_size.checked_mul(count)?, elem_align))
        }
        _ => {
            let instantiated = types.member(ty, &type_def.type_params, type_args);
            primitive_copy_layout_on_path(&instantiated, types, visiting, walk)
        }
    }
}

fn compute_copy_record_layout_on_path(
    type_def: &TypeDef,
    types: TypeDefView<'_>,
    visiting: &mut HashSet<String>,
    walk: &mut CopyLayoutWalk,
) -> Option<(usize, usize)> {
    compute_copy_record_layout_with_args_on_path(type_def, &[], types, visiting, walk)
}

fn compute_copy_record_layout_with_args_on_path(
    type_def: &TypeDef,
    type_args: &[Ty],
    types: TypeDefView<'_>,
    visiting: &mut HashSet<String>,
    walk: &mut CopyLayoutWalk,
) -> Option<(usize, usize)> {
    if type_def.fields.is_empty() {
        // Zero-size key is an ABI violation: `hew_hashmap_new_with_layout` aborts
        // when `key_layout.size == 0`.
        return None;
    }

    let mut offset: usize = 0;
    let mut max_align: usize = 1;

    // Walk fields in declaration order when available (populated by register_record_decl).
    // Fall back to alphabetical order for synthetic/test TypeDefs so layout tests
    // that build TypeDefs by hand still produce a deterministic result.
    let ordered_names: Vec<&String>;
    let mut alpha_sorted: Vec<&String>;
    let field_names: &[&String] = if type_def.field_order.is_empty() {
        alpha_sorted = type_def.fields.keys().collect();
        alpha_sorted.sort();
        &alpha_sorted
    } else {
        ordered_names = type_def.field_order.iter().collect();
        &ordered_names
    };

    for name in field_names {
        let field_ty = type_def.fields.get(*name)?;
        let (field_size, field_align) = primitive_copy_layout_member_on_path(
            field_ty, type_def, type_args, types, visiting, walk,
        )?;

        // Align the field start offset to the field's natural alignment.
        offset = align_up(offset, field_align);
        offset = offset.checked_add(field_size)?;
        if field_align > max_align {
            max_align = field_align;
        }
    }

    // Round the total size up to the struct's natural alignment.
    let total_size = align_up(offset, max_align);
    if total_size == 0 {
        return None;
    }

    Some((total_size, max_align))
}

/// Enforce the fail-closed output contract for `lowering_facts` after
/// [`Checker::finalize_lowering_facts`] has run.
///
/// Two conditions trigger removal of a [`LoweringFact`] entry:
///
/// 1. **Orphaned span** — the `SpanKey` is absent from the post-validation
///    `expr_types` map.  If the owning expression was pruned by
///    `validate_checker_output_contract` (leaked inference vars, cascading
///    `Ty::Error`, etc.) the corresponding lowering fact must also be dropped so
///    downstream serialization/codegen cannot observe a fact without a resolved
///    expression type.
///
/// 2. **Internally inconsistent fact** (defensive) — the `element_type` /
///    `abi_variant` pairing violates the checker-invariant.  In practice this
///    cannot occur through the normal construction path
///    (`LoweringFact::from_hashset_element_type`) but the check is kept as a
///    hard contract at the boundary so that any future serialization round-trip
///    or factory bypasses are caught at check time rather than in codegen.
///
/// Note: element types that resolve to `Ty::Error` are already handled earlier
/// in `finalize_lowering_facts` (silent drop, no new error).  The orphan-prune
/// here is a secondary defence for any path that might add facts after the main
/// validation pass.
pub(super) fn validate_lowering_facts_output_contract(
    lowering_facts: &mut HashMap<SpanKey, LoweringFact>,
    expr_types: &HashMap<SpanKey, Ty>,
) {
    use crate::lowering_facts::{HashSetAbi, HashSetElementType, LoweringKind};
    lowering_facts.retain(|key, fact| {
        // Condition 1: orphaned span.
        if !expr_types.contains_key(key) {
            return false;
        }
        // Condition 2: element_type ↔ abi_variant internal consistency.
        matches!(
            (fact.kind, fact.element_type, &fact.abi_variant),
            (
                LoweringKind::HashSet,
                HashSetElementType::I64 | HashSetElementType::U64,
                HashSetAbi::Int64
            ) | (
                LoweringKind::HashSet,
                HashSetElementType::Str,
                HashSetAbi::String
            )
        )
    });
}

fn ty_contains_error(ty: &Ty) -> bool {
    ty.contains_error()
}

fn variant_def_has_inference_var(variant: &VariantDef) -> bool {
    match variant {
        VariantDef::Unit => false,
        VariantDef::Tuple(fields) => fields.iter().any(Ty::has_inference_var),
        VariantDef::Struct(fields) => fields
            .iter()
            .map(|(_, field)| field)
            .any(Ty::has_inference_var),
    }
}

fn fn_sig_has_inference_var(sig: &FnSig) -> bool {
    sig.params
        .iter()
        .any(|parameter| parameter.ty.has_inference_var())
        || sig.return_type.has_inference_var()
}

fn variant_def_contains_error_type(variant: &VariantDef) -> bool {
    match variant {
        VariantDef::Unit => false,
        VariantDef::Tuple(fields) => fields.iter().any(ty_contains_error),
        VariantDef::Struct(fields) => fields.iter().any(|(_, ty)| ty_contains_error(ty)),
    }
}

fn type_def_shape_contains_error_type(type_def: &TypeDef) -> bool {
    type_def.fields.values().any(ty_contains_error)
        || type_def
            .variants
            .values()
            .any(variant_def_contains_error_type)
}

fn type_def_shape_has_inference_var(type_def: &TypeDef) -> bool {
    type_def.fields.values().any(Ty::has_inference_var)
        || type_def
            .variants
            .values()
            .any(variant_def_has_inference_var)
}

#[derive(Clone, Copy)]
enum ConcreteCollectionKind {
    Vec,
    HashSet,
    HashMap,
}

impl ConcreteCollectionKind {
    fn validate_named_collection(
        self,
        checker: &mut Checker,
        builtin: Option<BuiltinType>,
        args: &[Ty],
        span: &Span,
    ) -> Option<bool> {
        match self {
            Self::Vec if builtin == Some(BuiltinType::Vec) && args.len() == 1 => {
                Some(checker.validate_vec_element_type(&args[0], span))
            }
            Self::HashSet if builtin == Some(BuiltinType::HashSet) && args.len() == 1 => {
                // Skip admission when the element type is still unresolved or
                // erroneous: Ty::Var is not yet decidable (inference may
                // resolve it), and Ty::Error already has an upstream
                // diagnostic.  The dedicated deferred-admission paths
                // (validate_hashset_element_type from method-call sites) and
                // the inference-holes path handle those cases with proper
                // authority and without duplication.
                let resolved = checker.subst.resolve(&args[0]);
                if matches!(resolved, Ty::Var(_) | Ty::Error) {
                    return Some(true);
                }
                Some(checker.validate_hashset_element_type(&args[0], span))
            }
            Self::HashMap if builtin == Some(BuiltinType::HashMap) && args.len() == 2 => {
                // Same: skip admission for undecidable/erroneous args.
                let resolved_key = checker.subst.resolve(&args[0]);
                let resolved_val = checker.subst.resolve(&args[1]);
                if matches!(resolved_key, Ty::Var(_) | Ty::Error)
                    || matches!(resolved_val, Ty::Var(_) | Ty::Error)
                {
                    return Some(true);
                }
                Some(checker.validate_hashmap_key_value_types(&args[0], &args[1], span))
            }
            _ => None,
        }
    }
}

impl Checker {
    #[allow(
        clippy::too_many_lines,
        reason = "symbolic parameter transfer and its dependency worklist form one analysis"
    )]
    fn structural_parameter_demands(
        &self,
        demand: StructuralDemand,
    ) -> HashMap<crate::NominalId, HashSet<usize>> {
        fn dependencies(ty: &Ty, found: &mut HashSet<crate::NominalId>) {
            match ty {
                Ty::Named { head, args } => {
                    if let Some(id) = head.nominal() {
                        found.insert(id);
                    }
                    for arg in args {
                        dependencies(arg, found);
                    }
                }
                Ty::Tuple(items) => {
                    for item in items {
                        dependencies(item, found);
                    }
                }
                Ty::Array(item, _) | Ty::Slice(item) => dependencies(item, found),
                _ => {}
            }
        }
        fn parameters(
            ty: &Ty,
            demands: &HashMap<crate::NominalId, HashSet<usize>>,
            demand: StructuralDemand,
            found: &mut HashSet<crate::ParamHead>,
        ) {
            match ty {
                Ty::Named {
                    head: crate::TypeHead::Param(param),
                    args,
                } if args.is_empty() => {
                    found.insert(*param);
                }
                Ty::Named { head, args } => {
                    if head.is_actor() {
                        if matches!(demand, StructuralDemand::CloneBlocker) {
                            for arg in args {
                                parameters(arg, demands, demand, found);
                            }
                        }
                    } else if let Some(builtin) = head.builtin() {
                        let transparent = match demand {
                            StructuralDemand::VectorCallable => matches!(
                                builtin,
                                BuiltinType::Range | BuiltinType::Option | BuiltinType::Result
                            ),
                            StructuralDemand::CloneBlocker => {
                                !builtin.is_affine_clone_terminal() && !builtin.is_pipe_half()
                            }
                            StructuralDemand::RcPayload => matches!(
                                builtin,
                                BuiltinType::Option
                                    | BuiltinType::Result
                                    | BuiltinType::Vec
                                    | BuiltinType::HashSet
                                    | BuiltinType::HashMap
                            ),
                            StructuralDemand::ResourceHandle => {
                                builtin_carries_handle_contents(builtin)
                            }
                        };
                        if transparent {
                            for arg in args {
                                parameters(arg, demands, demand, found);
                            }
                        }
                    } else if let Some(id) = head.nominal() {
                        for index in demands.get(&id).into_iter().flatten() {
                            if let Some(arg) = args.get(*index) {
                                parameters(arg, demands, demand, found);
                            }
                        }
                    }
                }
                Ty::Tuple(items) => {
                    for item in items {
                        parameters(item, demands, demand, found);
                    }
                }
                Ty::Array(_, 0) if demand == StructuralDemand::ResourceHandle => {}
                Ty::Array(item, _) | Ty::Slice(item) => parameters(item, demands, demand, found),
                _ => {}
            }
        }
        let mut reverse: HashMap<crate::NominalId, HashSet<crate::NominalId>> = HashMap::default();
        for (id, definition) in &self.type_defs {
            let mut edges = HashSet::default();
            for member in Self::structural_member_types_for_type(definition) {
                dependencies(&member, &mut edges);
            }
            for dependency in edges {
                reverse.entry(dependency).or_default().insert(*id);
            }
        }
        let mut demands: HashMap<crate::NominalId, HashSet<usize>> = HashMap::default();
        let mut pending: std::collections::VecDeque<_> = self.type_defs.keys().copied().collect();
        let mut queued: HashSet<_> = pending.iter().copied().collect();
        while let Some(id) = pending.pop_front() {
            queued.remove(&id);
            let definition = &self.type_defs[&id];
            let stops_at_marker = match demand {
                StructuralDemand::VectorCallable => false,
                StructuralDemand::CloneBlocker | StructuralDemand::RcPayload => {
                    self.registry.is_resource(id) || self.registry.is_linear(id)
                }
                StructuralDemand::ResourceHandle => self.registry.is_resource(id),
            };
            if stops_at_marker {
                continue;
            }
            let mut found = HashSet::default();
            for member in Self::structural_member_types_for_type(definition) {
                parameters(&member, &demands, demand, &mut found);
            }
            let selected: HashSet<_> = definition
                .type_params
                .iter()
                .enumerate()
                .filter_map(|(index, param)| found.contains(param).then_some(index))
                .collect();
            if demands.get(&id) == Some(&selected) {
                continue;
            }
            demands.insert(id, selected);
            for dependent in reverse.get(&id).into_iter().flatten() {
                if queued.insert(*dependent) {
                    pending.push_back(*dependent);
                }
            }
        }
        demands
    }

    pub(super) fn validate_checker_output_contract(
        &mut self,
        expr_types: &mut HashMap<SpanKey, Ty>,
        type_defs: &mut crate::LayeredMap<crate::NominalId, TypeDef>,
        fn_sigs: &mut crate::LayeredMap<crate::DefId, FnSig>,
        call_type_args: &mut HashMap<SpanKey, Vec<Ty>>,
        record_init_type_args: &mut HashMap<SpanKey, Vec<Ty>>,
    ) {
        let covered_inference_vars = self.collect_output_contract_tracked_inference_vars();
        self.validate_expr_output_contract(expr_types, &covered_inference_vars);

        type_defs.local_mut().retain(|_, type_def| {
            if type_def_shape_has_inference_var(type_def)
                || type_def_shape_contains_error_type(type_def)
            {
                return false;
            }
            type_def.methods.retain(|_, sig| {
                !fn_sig_has_inference_var(sig)
                    && !signature_contains_error_type(&sig.params, &sig.return_type)
            });
            true
        });
        self.validate_handle_types_no_field_overlap(type_defs);

        fn_sigs.local_mut().retain(|id, sig| {
            // Compiler callables may use inference variables in their catalogue
            // signatures. The source handoff contract applies to checked bodies.
            self.defs.is_builtin_callable(*id)
                || (!fn_sig_has_inference_var(sig)
                    && !signature_contains_error_type(&sig.params, &sig.return_type))
        });
        Self::validate_call_type_args_output_contract(call_type_args, expr_types);
        Self::validate_record_init_type_args_output_contract(record_init_type_args, expr_types);
        self.validate_assign_target_output_contract();
        self.validate_method_call_output_contract(expr_types);
        self.validate_method_call_receiver_kinds_output_contract(type_defs, fn_sigs);
    }

    /// Validate that no type in `type_defs` is simultaneously registered as an
    /// opaque handle type in the module registry.
    ///
    /// A type cannot be both fieldless-opaque in the stdlib handle registry
    /// (`module_registry.handle_types`) and field-bearing in `TypeDef.fields`:
    /// the two representations are incompatible in codegen (the opaque-handle
    /// path versus the struct-layout path).  If both are present the
    /// opaque path silently wins, producing wrong codegen without a diagnostic.
    ///
    /// Only types with non-empty `fields` are checked — a user-declared type
    /// whose name coincidentally matches the short form of a stdlib handle type
    /// cannot trigger a false positive: user-declared names never contain `'.'`,
    /// so the only `type_defs` keys that can match a qualified handle name (e.g.
    /// `"tls.TlsStream"`) are those inserted by `register_qualified_type_alias`.
    /// That alias path is precisely the overlap scenario this check is meant to
    /// catch.
    pub(super) fn validate_handle_types_no_field_overlap(
        &mut self,
        type_defs: &mut crate::LayeredMap<crate::NominalId, TypeDef>,
    ) {
        let conflicts: Vec<(crate::NominalId, String)> = type_defs
            .iter()
            .filter_map(|(id, type_def)| {
                let name = self.defs.path(id.declaration());
                (!type_def.fields.is_empty() && self.module_registry.is_handle_type(name))
                    .then(|| (*id, name.to_string()))
            })
            .collect();

        for (id, name) in &conflicts {
            let span = self
                .type_def_spans
                .get(name.as_str())
                .cloned()
                .unwrap_or(0..0);
            self.report_error(
                TypeErrorKind::CheckerInvariant,
                &span,
                format!(
                    "type `{name}` is registered as an opaque handle but also declares \
                     fields; report this conflicting registration to the compiler maintainers"
                ),
            );
            type_defs.local_mut().remove(id);
        }
    }

    fn collect_output_contract_tracked_inference_vars(&self) -> HashSet<TypeVar> {
        let mut covered_inference_vars = self.reported_inference_vars.clone();
        for hole_vars in self
            .type_def_inference_holes
            .values()
            .chain(self.fn_sig_inference_holes.values())
            .chain(
                self.deferred_inference_holes
                    .iter()
                    .map(|hole| &hole.hole_vars),
            )
        {
            for hole_var in hole_vars {
                let resolved_hole = self.subst.resolve(&Ty::Var(*hole_var));
                collect_unresolved_inference_vars(&resolved_hole, &mut covered_inference_vars);
            }
        }
        for site in &self.deferred_monomorphic_sites {
            let resolved = self.subst.resolve(&site.ty);
            collect_unresolved_inference_vars(&resolved, &mut covered_inference_vars);
        }
        for admission in self.deferred_vec_admission.values() {
            let resolved = self.subst.resolve(&admission.elem_ty);
            collect_unresolved_inference_vars(&resolved, &mut covered_inference_vars);
        }
        covered_inference_vars
    }

    pub(super) fn validate_expr_output_contract(
        &mut self,
        expr_types: &mut HashMap<SpanKey, Ty>,
        covered_inference_vars: &HashSet<TypeVar>,
    ) {
        let mut seen_inference_spans: HashSet<SpanKey> = self
            .errors
            .iter()
            .filter(|e| e.kind == TypeErrorKind::InferenceFailed)
            .map(|e| SpanKey::in_module(&e.span, self.current_module_idx))
            .collect();
        let mut leaked: Vec<(SpanKey, bool)> = expr_types
            .iter()
            .filter_map(|(span, ty)| {
                let mut unresolved = HashSet::default();
                collect_unresolved_inference_vars(ty, &mut unresolved);
                (!unresolved.is_empty())
                    .then(|| (span.clone(), unresolved.is_subset(covered_inference_vars)))
            })
            .collect();
        // Report in source order, whatever the map's iteration order.
        leaked.sort_by_key(|(span, _)| (span.module_idx, span.start, span.end));
        for (span, covered) in leaked {
            expr_types.remove(&span);
            if covered || !seen_inference_spans.insert(span.clone()) {
                continue;
            }
            let mut err = TypeError::inference_failed(
                Span {
                    start: span.start,
                    end: span.end,
                },
                "this expression",
            );
            err.source_module = self.expr_type_source_modules.get(&span).cloned().flatten();
            self.errors.push(err);
        }
    }

    /// Refuse a generic call that leaves one of its callee's type parameters
    /// open: neither the arguments, the result nor a bound says what it is, so
    /// the call has to name it. A program that already failed is not judged,
    /// since an earlier error can be what left the parameter open. What the
    /// call leaves open is not reported again for its arguments.
    pub(super) fn report_unsettled_call_type_args(
        &mut self,
        call_type_args: &HashMap<SpanKey, Vec<Ty>>,
    ) {
        if !self.errors.is_empty() {
            return;
        }
        let mut open: Vec<_> = call_type_args
            .iter()
            .filter(|(site, _)| self.expr_types.contains_key(site))
            .filter_map(|(site, arguments)| {
                let index = arguments.iter().position(Ty::has_inference_var)?;
                let mut unsettled = HashSet::default();
                for argument in arguments {
                    collect_unresolved_inference_vars(argument, &mut unsettled);
                }
                let declaration = self.selected_callable_declaration_at(site)?;
                let signature = self.fn_sigs.get(&declaration)?;
                let parameter = signature.type_params.get(index)?.spelling;
                (!self.defs.is_builtin_callable(declaration))
                    .then(|| (site.clone(), parameter, declaration, unsettled))
            })
            .collect();
        open.sort_by_key(|(site, ..)| (site.module_idx, site.start, site.end));
        for (site, parameter, declaration, unsettled) in open {
            if unsettled.is_subset(&self.reported_inference_vars) {
                continue;
            }
            self.reported_inference_vars.extend(unsettled);
            let mut error = TypeError::new(
                TypeErrorKind::InferenceFailed,
                Span {
                    start: site.start,
                    end: site.end,
                },
                format!(
                    "cannot infer type parameter `{parameter}` of `{}`; name the type arguments \
                     on the call",
                    self.defs.display(declaration)
                ),
            );
            error.source_module = self.expr_type_source_modules.get(&site).cloned().flatten();
            self.errors.push(error);
        }
    }

    /// Validates `call_type_args` at the checker output boundary.
    ///
    /// Two conditions trigger removal:
    ///
    /// 1. **Orphaned span** — the `SpanKey` is absent from the post-validation
    ///    `expr_types` map, meaning the owning expression was pruned by
    ///    `validate_expr_output_contract` (leaked inference vars, cascading
    ///    errors, etc.).  This mirrors the fail-closed pruning already applied
    ///    to `method_call_receiver_kinds` / `method_call_rewrites`.
    /// 2. **Leaked inference variable** — any type argument still contains an
    ///    unresolved `Ty::Var`.  A call site whose type arguments are
    ///    unresolved must not cross the checker output boundary into codegen.
    fn validate_call_type_args_output_contract(
        call_type_args: &mut HashMap<SpanKey, Vec<Ty>>,
        expr_types: &HashMap<SpanKey, Ty>,
    ) {
        call_type_args.retain(|key, args| {
            expr_types.contains_key(key) && args.iter().all(|ty| !ty.has_inference_var())
        });
    }

    /// Validates `record_init_type_args` at the checker output boundary.
    ///
    /// Mirrors `validate_call_type_args_output_contract` for the record-init
    /// monomorphization surface:
    ///
    /// 1. **Orphaned span** — the `SpanKey` is absent from the post-validation
    ///    `expr_types` map (the initializer expression was pruned for leaked
    ///    inference vars or cascading errors). The associated type arguments
    ///    must not cross into HIR / MIR.
    /// 2. **Leaked inference variable** — any type argument still contains an
    ///    unresolved `Ty::Var`.  Downstream HIR monomorphization requires
    ///    every arg to be fully concrete.
    fn validate_record_init_type_args_output_contract(
        record_init_type_args: &mut HashMap<SpanKey, Vec<Ty>>,
        expr_types: &HashMap<SpanKey, Ty>,
    ) {
        record_init_type_args.retain(|key, args| {
            expr_types.contains_key(key) && args.iter().all(|ty| !ty.has_inference_var())
        });
    }

    /// Prune `method_call_receiver_kinds` and `method_call_rewrites` entries
    /// whose `SpanKey` is absent from the validated `expr_types` map.
    ///
    /// `expr_types` here is the post-validation map produced by
    /// `validate_expr_output_contract` — any span that was pruned there (due
    /// to leaked inference vars, cascading errors, etc.) is authoritative
    /// evidence that the corresponding method-call side-table entry is orphaned
    /// and must not leak to the output.  This mirrors the fail-closed contract
    /// already applied to `assign_target_kinds` / `assign_target_shapes`.
    fn validate_method_call_output_contract(&mut self, expr_types: &HashMap<SpanKey, Ty>) {
        self.method_call_receiver_kinds
            .retain(|key, _| expr_types.contains_key(key));
        self.method_call_rewrites
            .retain(|key, _| expr_types.contains_key(key));
        self.actor_method_dispatch.retain(|key, dispatch| {
            if !expr_types.contains_key(key) {
                return false;
            }
            match dispatch {
                ActorMethodKind::Message { .. } => true,
                // Output-contract pruning ONLY: retain the dispatch entry when
                // the reply type is fully resolved and error-free. This is NOT
                // the reply-type admissibility gate — a non-Send reply (`Rc`,
                // etc.) is rejected at record time by `record_actor_method_dispatch`
                // (methods.rs, `E_DUPLEX_NON_SEND`), and any reply the codegen
                // reply-drop classifier cannot prove safe to drop fails closed
                // there. Do not add a Send/handle rejection here; this
                // pass runs after type-checking and only graduates the
                // side-table to a validated contract.
                ActorMethodKind::Ask { reply_ty, .. } => {
                    !reply_ty.has_inference_var() && !reply_ty.contains_error()
                }
                // Same output-contract pruning as `Ask`: retain only when the
                // stream element type is fully resolved and error-free.
                ActorMethodKind::StreamProducer(_, elem_ty) => {
                    !elem_ty.has_inference_var() && !elem_ty.contains_error()
                }
            }
        });
    }

    /// Validates `method_call_receiver_kinds` at the checker output boundary.
    ///
    /// This pass graduates the side-table from producer discipline to a validated
    /// contract by asserting that every surviving entry references a type or trait
    /// that still exists in the resolved program environment, then pruning any that
    /// do not.
    ///
    /// A named receiver retains its resolved declaration, builtin, or binder
    /// identity. Nominals and binders must still have their checked facts.
    pub(super) fn validate_method_call_receiver_kinds_output_contract(
        &mut self,
        type_defs: &crate::LayeredMap<crate::NominalId, TypeDef>,
        fn_sigs: &crate::LayeredMap<crate::DefId, FnSig>,
    ) {
        let types = TypeDefView::new(&self.defs, type_defs, &self.registry.associated_types);
        // Collect known trait names before the mutable borrow on
        // `method_call_receiver_kinds` to avoid a split-borrow conflict.
        let known_trait_names: HashSet<String> = self
            .trait_defs
            .keys()
            .map(|id| self.defs.path(*id).to_string())
            .collect();

        let known_type_params: HashSet<_> = fn_sigs
            .values()
            .flat_map(|sig| sig.type_params.iter().map(|parameter| parameter.id))
            .collect();
        let opaque_types = &self.opaque_type_ids;
        let aliases = &self.type_aliases;

        let mut receiver_kinds = std::mem::take(&mut self.method_call_receiver_kinds);
        receiver_kinds.retain(|_, kind| match kind {
            MethodCallReceiverKind::LexicalBinding { binding_name } => !binding_name.is_empty(),
            MethodCallReceiverKind::ModuleBinding { module_name } => !module_name.is_empty(),
            MethodCallReceiverKind::EnumConstructorPath { head } => {
                matches!(
                    head.builtin(),
                    Some(BuiltinType::Option | BuiltinType::Result)
                ) || types
                    .of(*head)
                    .is_some_and(|def| def.kind == TypeDefKind::Enum)
            }
            MethodCallReceiverKind::NamedTypeInstance { head } => match head {
                crate::TypeHead::Builtin(_) => true,
                crate::TypeHead::Param(param) => known_type_params.contains(&param.id),
                crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal) => {
                    type_defs.contains_key(&nominal.id)
                        || opaque_types.contains(&nominal.id)
                        || aliases.contains_key(&nominal.id.declaration())
                }
            },
            MethodCallReceiverKind::ActorInstance { head } => types
                .of(*head)
                .is_some_and(|type_def| type_def.kind == TypeDefKind::Actor),
            MethodCallReceiverKind::HandleInstance { type_name } => !type_name.is_empty(),
            MethodCallReceiverKind::TraitObject { trait_name } => {
                known_trait_names.contains(trait_name)
            }
            MethodCallReceiverKind::StreamInstance { element_kind } => {
                matches!(element_kind.as_str(), "" | "string" | "bytes")
            }
            MethodCallReceiverKind::PrimitiveTraitImpl {
                trait_name,
                canonical_receiver,
            } => {
                // Retain only when the trait still exists and the canonical
                // receiver key still matches one we'd produce today (i.e.
                // the registration helper would still accept it), so stale
                // entries do not leak past the checker output boundary.
                let trait_known = known_trait_names.contains(trait_name);
                let receiver_known =
                    Self::is_known_primitive_or_builtin_canonical_key(canonical_receiver);
                trait_known && receiver_known
            }
        });
        self.method_call_receiver_kinds = receiver_kinds;
    }

    /// Whether `key` is a canonical receiver key the registration helper
    /// (`canonical_primitive_or_builtin_key_from_name`) would emit today.
    /// Mirrors the closed-set producer logic so the validator can fail
    /// closed on unknown keys rather than allowing arbitrary strings to
    /// survive the output boundary.
    fn is_known_primitive_or_builtin_canonical_key(key: &str) -> bool {
        matches!(
            key,
            "i8" | "i16"
                | "i32"
                | "i64"
                | "u8"
                | "u16"
                | "u32"
                | "u64"
                | "f32"
                | "f64"
                | "bool"
                | "char"
                | "string"
                | "bytes"
                | "duration"
                | "Vec"
                | "HashMap"
                | "HashSet"
        )
    }

    fn validate_assign_target_output_contract(&mut self) {
        let valid_keys: HashSet<_> = self
            .assign_target_kinds
            .keys()
            .filter(|key| self.assign_target_shapes.contains_key(*key))
            .cloned()
            .collect();
        self.assign_target_kinds
            .retain(|key, _| valid_keys.contains(key));
        self.assign_target_shapes
            .retain(|key, _| valid_keys.contains(key));
    }

    /// The element type of a `Stream<T>` / `Sink<T>` receiver. A missing
    /// argument is a fresh inference variable: admission is checked once the
    /// element is known (`element_admission_refusal`), never on a partial type.
    pub(super) fn stream_element_type(type_args: &[Ty]) -> Ty {
        type_args
            .first()
            .cloned()
            .unwrap_or(Ty::Var(TypeVar::fresh()))
    }

    /// Concrete key operations come from the exact semantic type and selected
    /// impl bounds. A bare template parameter is governed by its declared bound.
    pub(super) fn collection_key_marker_available(&self, ty: &Ty, marker: MarkerTrait) -> bool {
        let capability = match marker {
            MarkerTrait::Hash => crate::ValueCapability::Hash,
            MarkerTrait::Eq => crate::ValueCapability::Eq,
            _ => return self.registry.implements_marker(ty, marker),
        };
        if let Some(available) = self.abstract_type_carries_marker(ty, marker) {
            return available;
        }
        let Some(resolved) = self.resolved_value_type(ty) else {
            return false;
        };
        self.has_value_capability(&resolved, capability)
    }

    /// Whether values of a closed type compare or hash.
    pub(super) fn has_value_capability(
        &self,
        ty: &ResolvedTy,
        capability: crate::ValueCapability,
    ) -> bool {
        // An answer found inside a trait proof rests on that proof.
        let settled = self.impls_registered && self.active_trait_proofs.is_empty();
        let proven = || {
            self.proven_capabilities
                .0
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        };
        let query = (ty.clone(), capability);
        if settled && proven().contains(&query) {
            return true;
        }
        let available =
            crate::TypeFactService::new(self.type_fact_context_with_selection(), BTreeMap::new())
                .capability_plan(ty, capability)
                .is_ok_and(|selection| selection.is_some());
        if settled && available {
            proven().insert(query);
        }
        available
    }

    pub(super) fn validate_collection_key_capabilities(
        &mut self,
        ty: &Ty,
        collection: &str,
        span: &Span,
    ) -> bool {
        // Inserting an equal key or element releases the one it displaces,
        // and a set hands no element back, so a value that must be consumed
        // cannot be a key at all.
        if matches!(self.element_value_facts(ty), Ok((ValueClass::Linear, _))) {
            let role = if collection == "Set" {
                "an element of a `HashSet`"
            } else {
                "a `HashMap` key"
            };
            let message = format!(
                "`{}` is linear and cannot be {role}: an equal entry would release it \
                 implicitly; key the collection by an identifier and keep the linear \
                 value in a `HashMap` value or a `Vec`",
                ty.user_facing()
            );
            if !self.errors.iter().any(|error| error.message == message) {
                self.report_error(TypeErrorKind::LinearElementRelease, span, message);
            }
            return false;
        }
        let mut missing = Vec::new();
        for marker in [MarkerTrait::Hash, MarkerTrait::Eq] {
            if !self.collection_key_marker_available(ty, marker) {
                missing.push(marker.to_string());
            }
        }
        if missing.is_empty() {
            return true;
        }
        if !self.has_bounds_not_satisfied_at(span) {
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "`{}` does not satisfy the required bounds for `{collection}` ({})",
                    ty.user_facing(),
                    missing.join(" + ")
                ),
            );
        }
        false
    }

    /// Opaque declarations are nominal. Imported uses must carry the exact
    /// owner, so a same-leaf foreign type cannot inherit opacity.
    pub(super) fn is_user_opaque_type(&self, head: crate::TypeHead) -> bool {
        head.nominal()
            .is_some_and(|id| self.opaque_type_ids.contains(&id))
    }

    /// Tuple-record payloads deliberately leave `TypeDef::fields` empty
    /// because `.0`/`.1` access is not exposed. Their constructor signature is
    /// nevertheless the authoritative positional layout.
    pub(super) fn tuple_record_constructor_fields(
        &self,
        head: crate::TypeHead,
        type_def: &TypeDef,
    ) -> Vec<Ty> {
        if !matches!(type_def.kind, TypeDefKind::Struct | TypeDefKind::Record)
            || !type_def.fields.is_empty()
            || head
                .nominal()
                .is_some_and(|id| self.registry.is_resource(id))
        {
            return Vec::new();
        }
        head.nominal()
            .and_then(|id| self.fn_sigs.get(&id.declaration()))
            .filter(|sig| sig.return_type.head() == Some(head))
            .map(|sig| {
                sig.params
                    .iter()
                    .map(|parameter| parameter.ty.clone())
                    .collect()
            })
            .unwrap_or_default()
    }

    /// The §1.1 value class and clone kind of a collection element type.
    ///
    /// This is the one authority behind every element question the checker
    /// asks: whether a type may be a `Vec`, `HashMap`, `HashSet` or array
    /// element, whether it can be copied out of one, and whether the element
    /// carries an ownership obligation the collection has to release. It is
    /// the same rule SIR reads for ownership and physical MIR reads for the
    /// clone and destroy actions, so the checker and the backend cannot
    /// disagree about one element type.
    ///
    /// # Errors
    ///
    /// Returns the class rule's own refusal. A type the boundary cannot render
    /// as a [`ResolvedTy`] has no class either, and reports as
    /// [`ClassError::UnknownDeclaration`] on its spelling.
    pub(super) fn element_value_facts(
        &self,
        ty: &Ty,
    ) -> Result<(ValueClass, CloneKind), ClassError> {
        // The enclosing item's own parameters and their associated types
        // render as abstract parameters rather than as user nominals, so an
        // in-scope `T` reaches the class rule as the parameter it is and
        // refuses with `TypeParam` instead of as a declaration nobody wrote.
        let rendered =
            self.resolved_value_type(ty)
                .ok_or_else(|| ClassError::UnknownDeclaration {
                    name: self.subst.resolve(ty).user_facing().to_string(),
                })?;
        crate::value_class::classify_ty(
            &rendered,
            &crate::value_class::ClassContext::new(&self.class_declarations()),
        )
    }

    /// Why this type cannot be a collection element at all, if it cannot.
    ///
    /// A type with a class is storable: `BitCopy` rides the plain layout
    /// family and every other class the owned-element descriptor, whose clone
    /// and destroy actions come from the same class row. So the only refusals
    /// left are the class rule's own: a compiler-internal name that is never
    /// the type of a value, a callable whose declared copy capability
    /// contradicts what it captures, a declaration whose members reach it at a
    /// growing instantiation, and a spelling with no declaration behind it. An
    /// abstract parameter is substituted before the element ABI is chosen, so
    /// it refuses nothing here.
    pub(super) fn element_admission_refusal(&self, ty: &Ty) -> Option<(TypeErrorKind, String)> {
        // A failed type lookup already has a diagnostic. Its placeholder
        // has no declaration and must never look like a broken class table.
        if ty.contains_error() {
            return None;
        }
        match self.element_value_facts(ty) {
            Ok(_) | Err(ClassError::TypeParam { .. }) => None,
            // A declaration with no finite member walk is the class rule's own
            // limit, and it keeps that kind wherever it surfaces so one
            // declaration produces one named refusal.
            Err(error @ ClassError::RecursiveInstantiation { .. }) => Some((
                TypeErrorKind::ClassRecursion,
                format!("{error}; break the cycle by keeping the recursive type arguments fixed"),
            )),
            Err(error @ ClassError::UnknownDeclaration { .. }) if ty.has_inference_var() => Some((
                TypeErrorKind::InferenceFailed,
                format!("{error}; specify the element type"),
            )),
            // Stream annotations can name a trait or an internal carrier.
            // Neither describes a value the stream can yield.
            Err(error @ (ClassError::NotAValueType { .. } | ClassError::UnknownDeclaration { .. })) => Some((
                TypeErrorKind::CollectionElement,
                format!("{error}; specify the concrete type of the values stored or yielded"),
            )),
            Err(error @ (ClassError::CallableCloneConflict | ClassError::ImplConditionUnmet { .. })) => Some((
                TypeErrorKind::CheckerInvariant,
                format!("{error}; report this inconsistent element classification to the compiler maintainers"),
            )),
        }
    }

    /// Does this element carry an ownership obligation the collection must
    /// release, so its slots ride the owned-element descriptor ABI?
    ///
    /// A `BitCopy` element is bits in the buffer and a `View` borrows storage
    /// it does not own; every other class owns something. A class the rule
    /// refuses owns nothing this collection can be asked to release, and the
    /// refusal itself is reported by the admission site.
    pub(super) fn element_owns_heap(&self, ty: &Ty) -> bool {
        matches!(
            self.element_value_facts(ty),
            Ok((class, _)) if !matches!(class, ValueClass::BitCopy | ValueClass::View)
        )
    }

    /// Why this element type cannot be copied out of a collection, if it
    /// cannot.
    ///
    /// One authority: the element's §1.1 clone kind
    /// ([`crate::value_class::classify_ty`]). `xs[i]`, a range slice, a
    /// `HashMap` value read, cloning iteration and `Vec.clone` all copy an
    /// element into an independent owner, so they admit exactly the element
    /// types the class table gives a copy path.
    ///
    /// An abstract parameter has no class until it is substituted. A parameter
    /// carrying `Clone` promises every instantiation a copy path, so it blocks
    /// nothing; one without that bound promises nothing, and no later stage
    /// answers for it - the instance reaches the SIR verifier with no copy
    /// operation. Spec §3.8.1 puts that obligation on the declaration, so the
    /// blocker names the parameter and the bound it is missing.
    pub(super) fn element_clone_blocker(&self, ty: &Ty) -> Option<ElementCopyBlocker> {
        match self.element_value_facts(ty) {
            Ok((class, CloneKind::None)) => {
                let resolved = self.subst.resolve(ty).materialize_literal_defaults();
                let reason = resolved.shared_object_alternative().map_or_else(
                    || class_description(class).to_string(),
                    |shared| format!("a single-owner box, use `{shared}` for copies"),
                );
                Some(ElementCopyBlocker::Concrete(format!(
                    "`{}` ({reason})",
                    resolved.user_facing()
                )))
            }
            Ok(_) => None,
            Err(ClassError::TypeParam { param }) => {
                if self.param_carries_marker(param.id, MarkerTrait::Clone) {
                    None
                } else {
                    Some(ElementCopyBlocker::UnboundedParam(
                        param.spelling.to_string(),
                    ))
                }
            }
            Err(error) => Some(ElementCopyBlocker::Concrete(error.to_string())),
        }
    }

    /// What stops `operation` from copying the `part` of type `ty`. When a type
    /// parameter's bound answers, each instantiation owes the copy.
    pub(super) fn copied_element_blocker(
        &mut self,
        ty: &Ty,
        operation: &str,
        part: &'static str,
        span: &Span,
    ) -> Option<ElementCopyBlocker> {
        let blocker = self.element_clone_blocker(ty);
        if blocker.is_none() {
            self.require_element_copy(operation, part, ty, span);
        }
        blocker
    }

    /// A copy-requiring operation reached a value whose type is a type
    /// parameter with no `Clone` bound. The declaration, not whichever
    /// instantiation happens to be copyable, owns that obligation (spec
    /// §3.8.1).
    pub(super) fn report_unbounded_param_copy(
        &mut self,
        param: &str,
        operation: &str,
        span: &Span,
    ) {
        let owner = self
            .current_function
            .clone()
            .map_or_else(String::new, |name| format!(" of `{name}`"));
        self.report_error(
            TypeErrorKind::ElementNoCopy,
            span,
            format!(
                "`{operation}` needs a copy of `{param}`, but `{param}` has \
                 no `Clone` bound, so not every instantiation{owner} can supply one; declare \
                 `{param}: Clone`"
            ),
        );
    }

    /// How `for value in vec` binds each element.
    ///
    /// An element with a semantic clone is copied out per iteration.
    /// An element without one — a
    /// `#[resource]` or `#[linear]` type, an opaque handle, a channel half, a
    /// generator — is bound as a loan of the slot the vector still owns: the
    /// body may read it and call its borrowing methods, and the owning removal
    /// is the way to move it out. This includes plain trait objects.
    ///
    /// Inside a generic template the element is not a concrete layout yet, so
    /// the copy mode must be *proven from the bound*: an unbounded parameter is
    /// a resource at some monomorphization, and the borrowed form is the one
    /// that is sound at every instantiation.
    ///
    /// `None` means the element is not iterable at all and a diagnostic was
    /// reported.
    pub(super) fn vec_iteration_element_mode(
        &mut self,
        ty: &Ty,
        span: &Span,
    ) -> Option<VecIterationMode> {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if matches!(resolved, Ty::Error) {
            return None;
        }
        if self.clone_proven_element(&resolved) && self.element_clone_blocker(&resolved).is_none() {
            return Some(VecIterationMode::Clone);
        }
        let _ = span;
        Some(VecIterationMode::Borrow)
    }

    /// Whether every type-parameter occurrence in `ty` carries a `Clone` bound.
    ///
    /// A template's loop shape is fixed before its instantiations are known.
    /// A parameter without a `Clone` bound therefore iterates by borrow at
    /// every instantiation; copy-requiring APIs report the missing bound.
    fn clone_proven_element(&self, ty: &Ty) -> bool {
        if let Some(proven) = self.abstract_type_carries_marker(ty, MarkerTrait::Clone) {
            return proven;
        }
        match ty {
            Ty::Named { args, .. } => args.iter().all(|arg| self.clone_proven_element(arg)),
            Ty::Tuple(items) => items.iter().all(|item| self.clone_proven_element(item)),
            Ty::Array(elem, _) | Ty::Slice(elem) => self.clone_proven_element(elem),
            _ => true,
        }
    }

    /// Checker boundary for `xs[a..b]` over `Vec<T>`.
    ///
    /// A Vec range slice is an independent `Vec<T>`: every selected element is
    /// copied into the result. An element with no clone therefore has no slice,
    /// and the consuming drain is the operation that moves elements out.
    pub(super) fn validate_vec_slice_element_clone_type(&mut self, ty: &Ty, span: &Span) -> bool {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if matches!(resolved, Ty::Error) {
            return false;
        }
        let Some(blocker) =
            self.copied_element_blocker(&resolved, "xs[a..b]", "vector's elements", span)
        else {
            return true;
        };
        if let Some(param) = blocker.unbounded_param() {
            let param = param.to_string();
            self.report_unbounded_param_copy(&param, "xs[a..b]", span);
            return false;
        }
        let blocker = blocker.concrete_text();
        self.report_error(
            TypeErrorKind::ElementNoCopy,
            span,
            format!(
                "`Vec<{}>` cannot be range-sliced: a slice copies each \
                 element into an independent `Vec`, but {blocker} has no copy operation; use \
                 an owning removal such as `pop()` to move the elements out instead",
                resolved.user_facing()
            ),
        );
        false
    }

    /// Checker boundary for `xs.append(other)` over `Vec<T>`.
    ///
    /// `append` copies every element of `other` and leaves `other` its own,
    /// so an element with no clone has no `append`; moving the elements one
    /// by one with the consuming iterator is the way to join them.
    pub(super) fn validate_vec_append_element_clone_type(&mut self, ty: &Ty, span: &Span) -> bool {
        let Some(blocker) =
            self.copied_element_blocker(ty, "Vec.append", "vector's elements", span)
        else {
            return true;
        };
        if let Some(param) = blocker.unbounded_param() {
            let param = param.to_string();
            self.report_unbounded_param_copy(&param, "xs.append(other)", span);
            return false;
        }
        let blocker = blocker.concrete_text();
        self.report_error(
            TypeErrorKind::ElementNoCopy,
            span,
            format!(
                "`Vec<{}>` cannot `append`: it copies each element of its \
                 argument and leaves the argument its own, but {blocker} has no copy \
                 operation; move the elements with `for item in other.into_iter() {{ \
                 xs.push(item); }}` instead",
                ty.user_facing()
            ),
        );
        false
    }

    /// Validate `xs.get(i)` over `Vec<T>` and select its element read mode.
    ///
    /// A plain trait object lends its slot through the optional result.
    /// Copying reads need a concrete copy operation or a `Clone` bound.
    pub(super) fn vec_get_element_mode(
        &mut self,
        ty: &Ty,
        span: &Span,
    ) -> Option<VecIterationMode> {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if matches!(resolved, Ty::Error) {
            return None;
        }
        if matches!(resolved, Ty::TraitObject { .. }) {
            return self.vec_iteration_element_mode(&resolved, span);
        }
        let Some(blocker) = self.element_clone_blocker(&resolved) else {
            if !self.clone_proven_element(&resolved) {
                return Some(VecIterationMode::Borrow);
            }
            self.require_element_copy("Vec.get", "element", &resolved, span);
            return Some(VecIterationMode::Clone);
        };
        if let Some(param) = blocker.unbounded_param() {
            let param = param.to_string();
            self.report_unbounded_param_copy(&param, "Vec.get(i)", span);
            return None;
        }
        let blocker = blocker.concrete_text();
        self.report_error(
            TypeErrorKind::ElementNoCopy,
            span,
            format!(
                "`Vec<{}>` cannot be read with `get`: `get` copies the \
                 element out and leaves the vector's own in place, but {blocker} has no copy \
                 operation; use an owning removal such as `pop()` or `remove(i)`, or consuming \
                 iteration, to move the element out instead",
                resolved.user_facing()
            ),
        );
        None
    }

    /// Repeated visits to one expression create one copy obligation.
    /// Keep the declaration's bounds until the operation is known to copy.
    pub(super) fn defer_collection_value_copy(
        &mut self,
        ty: &Ty,
        collection: BuiltinType,
        operation: &str,
        span: &Span,
    ) {
        let type_param_bounds = self.active_param_bounds();
        let owner = self.current_callable_declaration();
        self.deferred_collection_value_copy
            .entry(SpanKey::in_module(span, self.current_module_idx))
            .or_insert_with(|| super::types::DeferredCollectionValueCopy {
                owner,
                span: span.clone(),
                val_ty: ty.clone(),
                collection,
                operation: operation.to_string(),
                source_module: self.current_module.clone(),
                type_param_bounds,
            });
    }

    /// Checker boundary for map value and set element copying operations.
    /// Projections, cloning and snapshot iteration require a copy operation;
    /// inserting, borrowing, removing and clearing affine elements do not.
    pub(super) fn validate_collection_value_clone_type(
        &mut self,
        ty: &Ty,
        collection: BuiltinType,
        operation: &str,
        span: &Span,
    ) -> bool {
        let resolved = self.subst.resolve(ty);
        if matches!(resolved, Ty::Error) {
            return false;
        }
        // Inference is still in flight here; the obligation is checked once the
        // value type has settled.
        if resolved.has_inference_var() {
            self.defer_collection_value_copy(ty, collection, operation, span);
            return true;
        }
        let part = if collection == BuiltinType::HashMap {
            "map's values"
        } else {
            "set's elements"
        };
        if let Some(blocker) =
            self.copied_element_blocker(ty, operation.trim_end_matches("()"), part, span)
        {
            if let Some(param) = blocker.unbounded_param() {
                let param = param.to_string();
                let operation = operation.to_string();
                self.report_unbounded_param_copy(&param, &operation, span);
                return false;
            }
            let blocker = blocker.concrete_text();
            let message = match collection {
                BuiltinType::HashMap => format!(
                    "`{operation}` copies each value out of the map, but \
                     the value type {blocker} has no copy operation; read it with `get(k)`, \
                     which borrows, or move it out with `remove(k)`"
                ),
                BuiltinType::HashSet => format!(
                    "`{operation}` copies each element out of the set, but \
                     the element type {blocker} has no copy operation; move the set instead \
                     of copying its elements"
                ),
                _ => unreachable!("copy projection admission names a map or set"),
            };
            self.report_error(TypeErrorKind::ElementNoCopy, span, message);
            return false;
        }
        true
    }

    pub(super) fn validate_hashmap_key_value_types(
        &mut self,
        key_ty: &Ty,
        val_ty: &Ty,
        span: &Span,
    ) -> bool {
        let resolved_key = self.subst.resolve(key_ty);
        let resolved_val = self.subst.resolve(val_ty);

        // Ty::Error: upstream already emitted a diagnostic; fail closed silently
        // to prevent cascading errors from admission logic.
        if matches!(resolved_key, Ty::Error) || matches!(resolved_val, Ty::Error) {
            return false;
        }

        // Registration sees legal forward references before their declarations
        // exist. Keep this obligation in the existing inference queue and check
        // it once the complete declaration graph and substitution are available.
        let type_param_bounds = self.active_param_bounds();
        self.deferred_hashmap_admission
            .entry(SpanKey::in_module(span, self.current_module_idx))
            .and_modify(|check| check.type_param_bounds.extend(&type_param_bounds))
            .or_insert_with(|| DeferredHashMapAdmission {
                span: span.clone(),
                key_ty: resolved_key.clone(),
                val_ty: resolved_val.clone(),
                source_module: self.current_module.clone(),
                type_param_bounds,
            });
        if !self.impls_registered
            || resolved_key.has_inference_var()
            || resolved_val.has_inference_var()
        {
            return true;
        }
        // Named keys wait until all impls are registered. Concrete operation
        // sites additionally prove the same capabilities through the resolver.
        if !self.validate_hashmap_value_shape(&resolved_val, span) {
            return false;
        }
        matches!(&resolved_key, Ty::Named { .. })
            || self.validate_collection_key_capabilities(&resolved_key, "Map", span)
    }

    /// A callable map value has no working ingress: its checked type carries a
    /// copy capability the map's value descriptor cannot name, so the runtime
    /// boundary would disagree with the declared value type. Refuse the shape
    /// here rather than at that boundary.
    fn validate_hashmap_value_shape(&mut self, val_ty: &Ty, span: &Span) -> bool {
        if val_ty.callable_signature().is_none() {
            return true;
        }
        let message = format!(
            "`HashMap<_, {}>` is not supported: a map cannot store a function directly; \
             store it in a record field or a `Vec` instead",
            val_ty.user_facing()
        );
        // The same annotation is admitted from both the declaration and the
        // operation that reads it; one diagnostic answers both.
        if !self.errors.iter().any(|error| error.message == message) {
            self.report_error(TypeErrorKind::CollectionElement, span, message);
        }
        false
    }

    pub(super) fn validate_hashmap_owned_element_types(
        &mut self,
        key_ty: &Ty,
        val_ty: &Ty,
        span: &Span,
    ) -> bool {
        self.validate_hashmap_key_value_types(key_ty, val_ty, span)
    }

    pub(super) fn validate_hashset_element_type(&mut self, elem_ty: &Ty, span: &Span) -> bool {
        let resolved = self.subst.resolve(elem_ty);

        // Ty::Error: upstream already emitted a diagnostic; fail closed silently
        // to prevent cascading errors from admission logic.
        if matches!(resolved, Ty::Error) {
            return false;
        }

        if Self::bare_param(&resolved).is_some() {
            return self.validate_collection_key_capabilities(&resolved, "Set", span);
        }

        // Ty::Var: inference is still in-flight at this call site.  Defer the
        // admission check until finalize_hashset_admission() runs after all
        // inference has settled, mirroring the HashMap deferred-admission pattern.
        if matches!(resolved, Ty::Var(_)) {
            self.deferred_hashset_admission
                .entry(SpanKey::in_module(span, self.current_module_idx))
                .or_insert_with(|| DeferredHashSetAdmission {
                    span: span.clone(),
                    elem_ty: elem_ty.clone(),
                    source_module: self.current_module.clone(),
                });
            return true; // optimistically admit; finalization will fail closed
        }

        if matches!(&resolved, Ty::Named { .. }) || !self.impls_registered {
            self.deferred_hashset_admission
                .entry(SpanKey::in_module(span, self.current_module_idx))
                .or_insert_with(|| DeferredHashSetAdmission {
                    span: span.clone(),
                    elem_ty: resolved,
                    source_module: self.current_module.clone(),
                });
            return true;
        }
        self.validate_collection_key_capabilities(&resolved, "Set", span)
    }

    /// Returns true if a `BoundsNotSatisfied` diagnostic has already been
    /// recorded at the exact span. Used by the collection-admissibility
    /// fail-closed paths to suppress duplicate emissions when the same
    /// type annotation is validated via multiple call sites (e.g. once
    /// from `validate_concrete_hashmap_type` and again from the
    /// right-hand-side expression's inferred-type validation).
    fn has_bounds_not_satisfied_at(&self, span: &Span) -> bool {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.errors.iter().any(|e| {
            matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)
                && SpanKey::in_module(&e.span, self.current_module_idx) == key
        })
    }

    pub(super) fn validate_hashset_owned_element_type(
        &mut self,
        elem_ty: &Ty,
        span: &Span,
    ) -> bool {
        self.validate_hashset_element_type(elem_ty, span)
    }

    /// The type of a declaration's member at one instance, each associated type
    /// it names projected where an impl answers it.
    pub(super) fn instantiate_type_def_member(
        &self,
        ty: &Ty,
        type_params: &[crate::ParamHead],
        type_args: &[Ty],
    ) -> Ty {
        let map: HashMap<crate::ParamHead, Ty> = type_params
            .iter()
            .zip(type_args.iter())
            .map(|(p, a)| (*p, a.clone()))
            .collect();
        self.project_assoc_types(&ty.substitute_type_params_parallel(&map))
    }

    pub(super) fn vec_element_has_copy_layout(&self, elem_ty: &Ty) -> bool {
        // A sink is pointer-width but not semantically Copy: duplicating a
        // producer handle must call `hew_sink_clone` so the pipe's handle
        // count is retained. Keep it on the owned descriptor lane even if the
        // representation marker reports a flat pointer layout.
        if matches!(
            elem_ty,
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Sink),
                ..
            }
        ) {
            return false;
        }
        self.registry.implements_marker(elem_ty, MarkerTrait::Copy)
            || primitive_copy_layout(elem_ty, self.type_def_view()).is_some()
    }

    /// True when a Vec element type transitively carries a function/closure
    /// value INSIDE a composite (record field, enum variant payload, tuple
    /// member, Option/Result/Range argument). A direct `Vec<fn(...)>` element
    /// is the supported boxed-pair class and is NOT flagged here — the caller
    /// exempts the top-level Function/Closure shape. Composite elements ride
    /// the layout/owned byte-copy ABIs, which would shallow-copy the embedded
    /// pair and alias its sole-owner environment box, so they fail closed at
    /// admission.
    pub(super) fn vec_element_contains_fn_value(&self, ty: &Ty) -> bool {
        self.vec_element_contains_fn_value_on_graph(ty, &mut StructuralTypeWalk::default())
    }

    fn vec_element_contains_fn_value_on_graph(
        &self,
        ty: &Ty,
        walk: &mut StructuralTypeWalk,
    ) -> bool {
        let resolved = self.subst.resolve(ty);
        if !walk.explored.insert(resolved.clone()) {
            return false;
        }
        if walk.growing(&resolved) {
            return walk
                .demanded_arguments(self, &resolved, StructuralDemand::VectorCallable)
                .iter()
                .any(|arg| self.vec_element_contains_fn_value_on_graph(arg, walk));
        }
        walk.active.push(resolved.clone());
        let found = (|| match &resolved {
            Ty::GenericCallable { .. } | Ty::Function { .. } | Ty::Closure { .. } => true,
            Ty::Tuple(elems) => elems
                .iter()
                .any(|elem| self.vec_element_contains_fn_value_on_graph(elem, walk)),
            Ty::Array(inner, _) | Ty::Slice(inner) => {
                self.vec_element_contains_fn_value_on_graph(inner, walk)
            }
            Ty::Named {
                head:
                    crate::TypeHead::Builtin(
                        BuiltinType::Range | BuiltinType::Option | BuiltinType::Result,
                    ),
                args,
                ..
            } => args
                .iter()
                .any(|arg| self.vec_element_contains_fn_value_on_graph(arg, walk)),
            Ty::Named { head, args } => {
                let Some(type_def) = self.head_type_def(*head).cloned() else {
                    return false;
                };
                let result = type_def.fields.values().any(|field_ty| {
                    let field_ty =
                        self.instantiate_type_def_member(field_ty, &type_def.type_params, args);
                    self.vec_element_contains_fn_value_on_graph(&field_ty, walk)
                }) || type_def.variants.values().any(|variant| match variant {
                    VariantDef::Unit => false,
                    VariantDef::Tuple(tys) => tys.iter().any(|ty| {
                        let ty = self.instantiate_type_def_member(ty, &type_def.type_params, args);
                        self.vec_element_contains_fn_value_on_graph(&ty, walk)
                    }),
                    VariantDef::Struct(fields) => fields.iter().any(|(_, ty)| {
                        let ty = self.instantiate_type_def_member(ty, &type_def.type_params, args);
                        self.vec_element_contains_fn_value_on_graph(&ty, walk)
                    }),
                });
                result
            }
            _ => false,
        })();
        walk.active.pop();
        found
    }

    pub(super) fn validate_resolved_vec_element_type(
        &mut self,
        resolved: &Ty,
        span: &Span,
    ) -> bool {
        if !self.validate_concrete_collection_types(resolved, span) {
            return false;
        }

        // Composite elements embedding a function value fail closed: the
        // layout/owned element ABIs byte-copy the element, which would
        // shallow-copy the closure pair and alias its sole-owner environment.
        // A direct Vec<fn(...)> element is the supported boxed-pair class.
        if resolved.callable_signature().is_none() && self.vec_element_contains_fn_value(resolved) {
            self.report_error(
                TypeErrorKind::CollectionElement,
                span,
                format!(
                    "`Vec<{}>` is not supported: the element type contains a function \
                         value, and each closure environment has a sole owner — store \
                         the functions directly in a vector instead",
                    resolved.user_facing()
                ),
            );
            return false;
        }

        true
    }

    pub(super) fn validate_vec_element_type(&mut self, elem_ty: &Ty, span: &Span) -> bool {
        let resolved = self.subst.resolve(elem_ty);
        if resolved.contains_error() {
            return false;
        }

        if resolved.has_inference_var() {
            self.deferred_vec_admission
                .entry(SpanKey::in_module(span, self.current_module_idx))
                .or_insert_with(|| DeferredVecAdmission {
                    span: span.clone(),
                    elem_ty: elem_ty.clone(),
                    source_module: self.current_module.clone(),
                });
            return true;
        }

        self.validate_resolved_vec_element_type(&resolved, span)
    }

    fn validate_concrete_collection_type(
        &mut self,
        ty: &Ty,
        span: &Span,
        collection: ConcreteCollectionKind,
    ) -> bool {
        let resolved = self.subst.resolve(ty);
        match resolved.callable_body() {
            Ty::Named { head, args } => {
                if let Some(result) =
                    collection.validate_named_collection(self, head.builtin(), args, span)
                {
                    return result;
                }
                args.iter()
                    .all(|arg| self.validate_concrete_collection_type(arg, span, collection))
            }
            Ty::Tuple(elems) => elems
                .iter()
                .all(|elem| self.validate_concrete_collection_type(elem, span, collection)),
            Ty::Array(elem, _) | Ty::Slice(elem) => {
                self.validate_concrete_collection_type(elem, span, collection)
            }
            Ty::Function { params, ret, .. } => {
                params.iter().all(|param| {
                    self.validate_concrete_collection_type(&param.ty, span, collection)
                }) && self.validate_concrete_collection_type(ret, span, collection)
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                params.iter().all(|param| {
                    self.validate_concrete_collection_type(&param.ty, span, collection)
                }) && self.validate_concrete_collection_type(ret, span, collection)
                    && captures.iter().all(|capture| {
                        self.validate_concrete_collection_type(capture, span, collection)
                    })
            }
            Ty::Pointer { pointee, .. } => {
                self.validate_concrete_collection_type(pointee, span, collection)
            }
            Ty::TraitObject { traits } => traits.iter().all(|bound| {
                bound
                    .args
                    .iter()
                    .all(|arg| self.validate_concrete_collection_type(arg, span, collection))
            }),
            _ => true,
        }
    }

    pub(super) fn validate_concrete_vec_type(&mut self, ty: &Ty, span: &Span) -> bool {
        self.validate_concrete_collection_type(ty, span, ConcreteCollectionKind::Vec)
    }

    pub(super) fn validate_concrete_hashset_type(&mut self, ty: &Ty, span: &Span) -> bool {
        self.validate_concrete_collection_type(ty, span, ConcreteCollectionKind::HashSet)
    }

    pub(super) fn validate_concrete_collection_types(&mut self, ty: &Ty, span: &Span) -> bool {
        let hashmap_ok = self.validate_concrete_hashmap_type(ty, span);
        let hashset_ok = self.validate_concrete_hashset_type(ty, span);
        let vec_ok = self.validate_concrete_vec_type(ty, span);
        hashmap_ok && hashset_ok && vec_ok
    }

    pub(super) fn make_vec_type(&mut self, elem_ty: Ty, span: &Span) -> Ty {
        let ty = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            args: vec![elem_ty],
        };
        self.validate_concrete_vec_type(&ty, span);
        ty
    }

    pub(super) fn validate_concrete_hashmap_type(&mut self, ty: &Ty, span: &Span) -> bool {
        self.validate_concrete_collection_type(ty, span, ConcreteCollectionKind::HashMap)
    }

    fn rc_payload_clone_drop_supported(&self, ty: &Ty) -> bool {
        self.rc_payload_clone_drop_supported_on_graph(ty, false, &mut RcTypeWalk::default())
    }

    fn rc_payload_clone_drop_supported_member(
        &self,
        ty: &Ty,
        supplied: bool,
        walk: &mut RcTypeWalk,
    ) -> bool {
        if supplied {
            let resolved = self.subst.resolve(ty);
            let recursive_inline_argument = walk.inline.contains(&resolved) || (walk.reach.growing(&resolved) && walk.inline.iter().any(|ancestor| matches!((&resolved, ancestor), (Ty::Named { head, .. }, Ty::Named { head: previous, .. }) if head == previous)));
            if recursive_inline_argument {
                return false;
            }
        }
        self.rc_payload_clone_drop_supported_on_graph(ty, supplied, walk)
    }

    fn rc_payload_clone_drop_supported_on_graph(
        &self,
        ty: &Ty,
        through_indirection: bool,
        walk: &mut RcTypeWalk,
    ) -> bool {
        let previous = through_indirection.then(|| std::mem::take(&mut walk.inline));
        let supported = self.rc_payload_clone_drop_supported_state(ty, walk);
        if let Some(previous) = previous {
            walk.inline = previous;
        }
        supported
    }

    #[allow(
        clippy::too_many_lines,
        reason = "the closed type-shape match keeps aggregate admission auditable in one place"
    )]
    fn rc_payload_clone_drop_supported_state(&self, ty: &Ty, walk: &mut RcTypeWalk) -> bool {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if walk.inline.contains(&resolved) {
            return false;
        }
        if !walk.reach.explored.insert(resolved.clone()) {
            return true;
        }
        if walk.reach.growing(&resolved) {
            let inline_growth = walk.reach.active.iter().any(|ancestor| {
                walk.inline.contains(ancestor) && matches!((&resolved, ancestor), (Ty::Named { head, .. }, Ty::Named { head: previous, .. }) if head == previous)
            });
            if inline_growth {
                return false;
            }
            return walk
                .reach
                .demanded_arguments(self, &resolved, StructuralDemand::RcPayload)
                .iter()
                .all(|arg| self.rc_payload_clone_drop_supported_on_graph(arg, true, walk));
        }
        walk.reach.active.push(resolved.clone());
        walk.inline.insert(resolved.clone());
        let supported = (|| {
            match &resolved {
                Ty::Error | Ty::String | Ty::Bytes => true,
                Ty::Var(_)
                | Ty::AssocType { .. }
                | Ty::Slice(_)
                | Ty::GenericCallable { .. }
                | Ty::Function { .. }
                | Ty::Closure { .. }
                | Ty::TraitObject { .. }
                | Ty::CancellationToken
                | Ty::Task(_)
                | Ty::Borrow { .. }
                | Ty::Pointer { .. } => false,
                Ty::Tuple(elems) => elems
                    .iter()
                    .all(|elem| self.rc_payload_clone_drop_supported_on_graph(elem, false, walk)),
                Ty::Array(elem, _) => {
                    self.rc_payload_clone_drop_supported_on_graph(elem, false, walk)
                }
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Rc | BuiltinType::Weak),
                    args,
                    ..
                } => args.len() == 1,
                Ty::Named {
                    head: head @ crate::TypeHead::Builtin(builtin),
                    args,
                } => match builtin {
                    BuiltinType::Option | BuiltinType::Result => args
                        .iter()
                        .all(|arg| self.rc_payload_clone_drop_supported_on_graph(arg, false, walk)),
                    BuiltinType::Vec | BuiltinType::HashSet => args.first().is_some_and(|arg| {
                        args.len() == 1
                            && self.rc_payload_clone_drop_supported_on_graph(arg, true, walk)
                    }),
                    BuiltinType::HashMap => {
                        args.len() == 2
                            && self.rc_payload_clone_drop_supported_on_graph(&args[0], false, walk)
                            && self.rc_payload_clone_drop_supported_on_graph(&args[1], true, walk)
                    }
                    _ => {
                        !self.registry.is_owned_handle(*head)
                            && !self.is_user_opaque_type(*head)
                            && self
                                .registry
                                .implements_marker(&resolved, MarkerTrait::Copy)
                    }
                },
                Ty::Named {
                    head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)),
                    args,
                } => {
                    if self.registry.is_owned_handle(*head)
                        || self.is_user_opaque_type(*head)
                        || head.nominal().is_some_and(|id| self.registry.is_linear(id))
                    {
                        return false;
                    }
                    // A `#[resource]` releases through its own `close`, which the
                    // shared allocation installs as the payload destructor. Its
                    // fields belong to that close, not to this walk. `#[linear]`
                    // stays refused: a shared handle can outlive every path that
                    // would consume it.
                    if head
                        .nominal()
                        .is_some_and(|id| self.registry.is_resource(id))
                    {
                        return true;
                    }
                    let Some(type_def) = self.head_type_def(*head).cloned() else {
                        return self
                            .registry
                            .implements_marker(&resolved, MarkerTrait::Copy);
                    };
                    if !matches!(
                        type_def.kind,
                        TypeDefKind::Record | TypeDefKind::Struct | TypeDefKind::Enum
                    ) {
                        return false;
                    }
                    let fields_ok = type_def.fields.values().all(|field| {
                        let supplied = matches!(field, Ty::Named { head: crate::TypeHead::Param(_), args } if args.is_empty());
                        let field = self.instantiate_type_def_member(field, &type_def.type_params, args);
                        self.rc_payload_clone_drop_supported_member(&field, supplied, walk)
                    });
                    let variants_ok = fields_ok
                        && type_def.variants.values().all(|variant| match variant {
                            VariantDef::Unit => true,
                            VariantDef::Tuple(fields) => fields.iter().all(|field| {
                                let supplied = matches!(field, Ty::Named { head: crate::TypeHead::Param(_), args } if args.is_empty());
                                let field = self.instantiate_type_def_member(field, &type_def.type_params, args);
                                self.rc_payload_clone_drop_supported_member(
                                    &field, supplied, walk,
                                )
                            }),
                            VariantDef::Struct(fields) => fields.iter().all(|(_, field)| {
                                let supplied = matches!(field, Ty::Named { head: crate::TypeHead::Param(_), args } if args.is_empty());
                                let field = self.instantiate_type_def_member(field, &type_def.type_params, args);
                                self.rc_payload_clone_drop_supported_member(
                                    &field, supplied, walk,
                                )
                            }),
                        });
                    variants_ok
                }
                _ => self
                    .registry
                    .implements_marker(&resolved, MarkerTrait::Copy),
            }
        })();
        walk.inline.remove(&resolved);
        walk.reach.active.pop();
        supported
    }

    pub(super) fn validate_rc_payload_type(&mut self, ty: &Ty, span: &Span) -> bool {
        let resolved = self.subst.resolve(ty);
        let unresolved_generic =
            matches!(&resolved, Ty::Var(_)) || Self::bare_param(&resolved).is_some();
        if unresolved_generic {
            self.report_error(
                TypeErrorKind::RcPayload,
                span,
                format!(
                    "`Rc<{}>` needs a concrete payload type; construct the handle after \
                     choosing a Copy type or a type with known clone and drop operations",
                    resolved.user_facing()
                ),
            );
            return false;
        }
        if self.rc_payload_clone_drop_supported(&resolved) {
            return true;
        }

        self.report_error(
            TypeErrorKind::RcPayload,
            span,
            format!(
                "`Rc<{}>` is not supported because its payload has no complete \
                 aggregate clone/drop strategy; keep linear values and opaque handles \
                 outside the payload and store a copyable identifier instead",
                resolved.user_facing()
            ),
        );
        false
    }
}

#[cfg(test)]
mod tests {
    fn checker_nominal(checker: &mut Checker, path: &str) -> crate::NominalId {
        crate::NominalId::from_minted_declaration(checker.defs.mint_for_test(path))
    }

    use super::*;
    use crate::module_registry::ModuleRegistry;

    #[test]
    fn structural_type_queries_follow_generic_swaps_and_shared_cycles() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let flip = checker_nominal(&mut checker, "Flip");
        let a = Ty::Named {
            head: crate::TypeHead::Param(crate::ParamHead::for_test("A")),
            args: vec![],
        };
        let b = Ty::Named {
            head: crate::TypeHead::Param(crate::ParamHead::for_test("B")),
            args: vec![],
        };
        let swapped = Ty::named_in(&checker.defs, "Flip", vec![b, a.clone()]);
        checker.type_defs.insert(
            flip,
            make_generic_record(
                "Flip",
                vec!["A", "B"],
                vec![("value", a), ("next", Ty::option(swapped))],
            ),
        );
        let callable = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![],
            ret: Box::new(Ty::I64),
        };
        let root = Ty::named_in(&checker.defs, "Flip", vec![Ty::I64, callable]);
        assert!(
            checker.vec_element_contains_fn_value(&root),
            "a finite parameter swap must reveal the second argument"
        );

        let leaf = checker_nominal(&mut checker, "Node0");
        let node = Ty::named_in(&checker.defs, "Node0", vec![]);
        checker.type_defs.insert(
            leaf,
            make_record(
                "Node0",
                vec![(
                    "next",
                    Ty::builtin_named(BuiltinType::Vec, vec![node.clone()]),
                )],
            ),
        );
        let mut root = node;
        for level in 1..=24 {
            let name = format!("Node{level}");
            let id = checker_nominal(&mut checker, &name);
            checker.type_defs.insert(
                id,
                make_record(&name, vec![("left", root.clone()), ("right", root)]),
            );
            root = Ty::named_in(&checker.defs, &name, vec![]);
        }
        assert!(!checker.vec_element_contains_fn_value(&root));
        assert!(
            checker.rc_payload_clone_drop_supported(&root),
            "a shared type DAG reaching a collection cycle has a complete payload strategy"
        );
    }

    #[test]
    fn rc_payload_queries_distinguish_inline_cycles_and_finite_parameters() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let node = checker_nominal(&mut checker, "Node");
        let edge = checker_nominal(&mut checker, "Edge");
        let node_ty = Ty::named_in(&checker.defs, "Node", vec![]);
        let edge_ty = Ty::named_in(&checker.defs, "Edge", vec![]);
        checker.type_defs.insert(
            node,
            make_record(
                "Node",
                vec![(
                    "edges",
                    Ty::builtin_named(BuiltinType::Vec, vec![edge_ty.clone()]),
                )],
            ),
        );
        checker
            .type_defs
            .insert(edge, make_record("Edge", vec![("next", node_ty.clone())]));
        assert!(checker.rc_payload_clone_drop_supported(&node_ty));
        checker
            .type_defs
            .get_mut(&node)
            .unwrap()
            .fields
            .insert("edges".into(), edge_ty);
        assert!(
            !checker.rc_payload_clone_drop_supported(&node_ty),
            "removing the collection creates an inline-size cycle"
        );

        let wrap = checker_nominal(&mut checker, "Wrap");
        let parameter = Ty::Named {
            head: crate::TypeHead::Param(crate::ParamHead::for_test("T")),
            args: vec![],
        };
        checker.type_defs.insert(
            wrap,
            make_generic_record("Wrap", vec!["T"], vec![("value", parameter)]),
        );
        let finite = Ty::named_in(
            &checker.defs,
            "Wrap",
            vec![Ty::named_in(&checker.defs, "Wrap", vec![Ty::I64])],
        );
        assert!(
            checker.rc_payload_clone_drop_supported(&finite),
            "a finite supplied nested argument is not an inline declaration cycle"
        );
        checker.type_defs.get_mut(&node).unwrap().fields.insert(
            "edges".into(),
            Ty::named_in(&checker.defs, "Wrap", vec![node_ty.clone()]),
        );
        assert!(
            !checker.rc_payload_clone_drop_supported(&node_ty),
            "a parameter must not erase an actual inline declaration cycle"
        );
    }

    #[test]
    fn rc_payload_queries_preserve_relevant_growing_arguments() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let grow = checker_nominal(&mut checker, "Grow");
        let t = Ty::Named {
            head: crate::TypeHead::Param(crate::ParamHead::for_test("T")),
            args: vec![],
        };
        let next = Ty::builtin_named(
            BuiltinType::Vec,
            vec![Ty::named_in(
                &checker.defs,
                "Grow",
                vec![Ty::builtin_named(BuiltinType::Vec, vec![t.clone()])],
            )],
        );
        checker.type_defs.insert(
            grow,
            make_generic_record("Grow", vec!["T"], vec![("next", next)]),
        );
        let callable = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![],
            ret: Box::new(Ty::I64),
        };
        let root = Ty::named_in(&checker.defs, "Grow", vec![callable]);
        assert!(
            checker.rc_payload_clone_drop_supported(&root),
            "unused growing arguments do not store callable values"
        );
        checker
            .type_defs
            .get_mut(&grow)
            .unwrap()
            .fields
            .insert("value".into(), t);
        assert!(
            !checker.rc_payload_clone_drop_supported(&root),
            "a stored growing argument retains its unsupported callable leaf"
        );
        let parameter = Ty::param(crate::ParamHead::for_test("T"));
        let function = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![],
            ret: Box::new(parameter.clone()),
        };
        let next = Ty::builtin_named(
            BuiltinType::Vec,
            vec![Ty::named_in(&checker.defs, "Grow", vec![function])],
        );
        let definition = checker.type_defs.get_mut(&grow).unwrap();
        definition.fields.remove("value");
        definition.fields.insert("next".into(), next);
        let root = Ty::named_in(&checker.defs, "Grow", vec![Ty::I64]);
        assert!(
            checker.rc_payload_clone_drop_supported(&root),
            "function-wrapped phantom arguments must reach a fixed point"
        );
        checker
            .type_defs
            .get_mut(&grow)
            .unwrap()
            .fields
            .insert("value".into(), parameter);
        assert!(
            !checker.rc_payload_clone_drop_supported(&root),
            "a function introduced by recursive substitution remains an unsupported stored value"
        );
    }

    #[test]
    fn ty_contains_error_recurses_through_named_and_closure_types() {
        let ty = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::named_for_test(
                "Result",
                vec![Ty::I32, Ty::Tuple(vec![Ty::Error])],
            ))],
            ret: Box::new(Ty::Bool),
            captures: vec![],
        };

        assert!(ty_contains_error(&ty));
    }

    #[test]
    fn signature_contains_error_type_flags_error_anywhere_in_signature() {
        let params = vec![crate::CallableParameter::borrowed(Ty::I32)];
        let ret = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::Tuple(vec![
                Ty::Error,
            ]))],
            ret: Box::new(Ty::Bool),
        };

        assert!(signature_contains_error_type(&params, &ret));
        assert!(!signature_contains_error_type(
            &[crate::CallableParameter::borrowed(Ty::I32)],
            &Ty::Bool
        ));
    }

    /// `validate_checker_output_contract` must
    /// remove `fn_sigs` entries whose parameter or return types contain
    /// `Ty::Error` so they cannot propagate into serialization/codegen.
    #[test]
    fn validate_checker_output_contract_prunes_fn_sigs_with_error_type() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));

        let mut fn_sigs = crate::LayeredMap::from([
            (
                crate::DefId::for_test("good_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::I32)],
                    return_type: Ty::Bool,
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("error_param_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::Error)],
                    return_type: Ty::I32,
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("error_return_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::I32)],
                    return_type: Ty::Error,
                    ..FnSig::default()
                },
            ),
        ]);

        let mut expr_types = HashMap::default();
        let mut type_defs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            fn_sigs.contains_key(&crate::DefId::for_test("good_fn")),
            "clean signature must survive the contract check"
        );
        assert!(
            !fn_sigs.contains_key(&crate::DefId::for_test("error_param_fn")),
            "signature with Ty::Error in params must be pruned"
        );
        assert!(
            !fn_sigs.contains_key(&crate::DefId::for_test("error_return_fn")),
            "signature with Ty::Error as return type must be pruned"
        );
    }

    #[test]
    fn validate_checker_output_contract_prunes_unresolved_channel_signature_elements() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let normalized_param_var = TypeVar::fresh();
        let normalized_return_var = TypeVar::fresh();
        let leaked_param_var = TypeVar::fresh();
        let leaked_return_var = TypeVar::fresh();

        let mut fn_sigs = crate::LayeredMap::from([
            (
                crate::DefId::for_test("good_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::I32)],
                    return_type: Ty::Bool,
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("normalized_param_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::named_for_test(
                        "Sender",
                        vec![Ty::Var(normalized_param_var)],
                    ))],
                    return_type: Ty::Unit,
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("normalized_return_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::I32)],
                    return_type: Ty::named_for_test(
                        "Receiver",
                        vec![Ty::Var(normalized_return_var)],
                    ),
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("leaked_param_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::Tuple(vec![
                        Ty::Var(leaked_param_var),
                    ]))],
                    return_type: Ty::Unit,
                    ..FnSig::default()
                },
            ),
            (
                crate::DefId::for_test("leaked_return_fn"),
                FnSig {
                    params: vec![crate::CallableParameter::borrowed(Ty::I32)],
                    return_type: Ty::option(Ty::Var(leaked_return_var)),
                    ..FnSig::default()
                },
            ),
        ]);

        let mut expr_types = HashMap::default();
        let mut type_defs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            fn_sigs.contains_key(&crate::DefId::for_test("good_fn")),
            "clean signature must survive the contract check"
        );
        assert!(!fn_sigs.contains_key(&crate::DefId::for_test("normalized_param_fn")));
        assert!(!fn_sigs.contains_key(&crate::DefId::for_test("normalized_return_fn")));
        assert!(
            !fn_sigs.contains_key(&crate::DefId::for_test("leaked_param_fn")),
            "signature with a real untracked Ty::Var in params must be pruned"
        );
        assert!(
            !fn_sigs.contains_key(&crate::DefId::for_test("leaked_return_fn")),
            "signature with a real untracked Ty::Var in return type must be pruned"
        );
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "exercise channel handle fields, variants, and methods in one focused regression"
    )]
    fn validate_checker_output_contract_prunes_unresolved_channel_member_elements() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let normalized_field_var = TypeVar::fresh();
        let normalized_variant_var = TypeVar::fresh();
        let normalized_method_var = TypeVar::fresh();
        let leaked_field_var = TypeVar::fresh();
        let leaked_variant_var = TypeVar::fresh();

        let mut type_defs = crate::LayeredMap::from([
            (
                checker_nominal(&mut checker, "Good"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "Good".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([("value".to_string(), Ty::I32)]),
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
            (
                checker_nominal(&mut checker, "NormalizedHandles"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "NormalizedHandles".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([(
                        "tx".to_string(),
                        Ty::named_for_test("Sender", vec![Ty::Var(normalized_field_var)]),
                    )]),
                    implicit_variant_fields: HashMap::default(),
                    variants: HashMap::from_iter([(
                        "Recv".to_string(),
                        VariantDef::Tuple(vec![Ty::named_for_test(
                            "Receiver",
                            vec![Ty::Var(normalized_variant_var)],
                        )]),
                    )]),
                    methods: HashMap::from_iter([(
                        "close".to_string(),
                        FnSig {
                            params: vec![crate::CallableParameter::borrowed(Ty::named_for_test(
                                "Sender",
                                vec![Ty::Var(normalized_method_var)],
                            ))],
                            return_type: Ty::Unit,
                            ..FnSig::default()
                        },
                    )]),
                    doc_comment: None,
                    field_order: vec!["tx".to_string()],
                    is_indirect: false,
                },
            ),
            (
                checker_nominal(&mut checker, "LeakedField"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "LeakedField".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([(
                        "value".to_string(),
                        Ty::Tuple(vec![Ty::Var(leaked_field_var)]),
                    )]),
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
            (
                checker_nominal(&mut checker, "LeakedVariant"),
                TypeDef {
                    kind: TypeDefKind::Enum,
                    name: "LeakedVariant".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    variants: HashMap::from_iter([(
                        "Recv".to_string(),
                        VariantDef::Tuple(vec![Ty::Var(leaked_variant_var)]),
                    )]),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
        ]);

        let mut expr_types = HashMap::default();
        let mut fn_sigs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            type_defs.contains_key(&checker_nominal(&mut checker, "Good")),
            "concrete type definitions must survive the contract check"
        );
        assert!(
            !type_defs.contains_key(&checker_nominal(&mut checker, "NormalizedHandles")),
            "a channel endpoint with an unresolved element must be pruned, not erased"
        );
        assert!(
            !type_defs.contains_key(&checker_nominal(&mut checker, "LeakedField")),
            "type definitions with real untracked Ty::Var fields must be pruned"
        );
        assert!(
            !type_defs.contains_key(&checker_nominal(&mut checker, "LeakedVariant")),
            "type definitions with real untracked Ty::Var variants must be pruned"
        );
    }

    #[test]
    fn validate_expr_output_contract_reports_and_prunes_ty_var_leak() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let leaked_span = SpanKey {
            start: 10,
            end: 20,
            module_idx: 0,
        };
        let leaked_var = TypeVar::fresh();
        let mut expr_types = HashMap::from_iter([(leaked_span.clone(), Ty::Var(leaked_var))]);

        checker.validate_expr_output_contract(&mut expr_types, &HashSet::default());

        assert!(
            expr_types.is_empty(),
            "unresolved Ty::Var must be pruned from checker output: {expr_types:?}"
        );
        let inference_failed: Vec<_> = checker
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::InferenceFailed)
            .collect();
        assert_eq!(
            inference_failed.len(),
            1,
            "expected a single InferenceFailed diagnostic for the leaked expr type: {:?}",
            checker.errors
        );
        assert_eq!(inference_failed[0].span.start, leaked_span.start);
        assert_eq!(inference_failed[0].span.end, leaked_span.end);
    }

    /// `validate_method_call_receiver_kinds_output_contract` retains entries
    /// for types that exist in the resolved `type_defs` map and prunes those
    /// that do not.
    #[test]
    fn validate_method_call_receiver_kinds_prunes_unknown_named_type_entries() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));

        let known_key = SpanKey {
            start: 10,
            end: 20,
            module_idx: 0,
        };
        let unknown_key = SpanKey {
            start: 30,
            end: 40,
            module_idx: 0,
        };

        let widget = checker_nominal(&mut checker, "Widget");
        checker.method_call_receiver_kinds.insert(
            known_key.clone(),
            MethodCallReceiverKind::NamedTypeInstance {
                head: crate::TypeHead::of_declaration(&checker.defs, widget),
            },
        );
        let phantom = checker_nominal(&mut checker, "Phantom");
        checker.method_call_receiver_kinds.insert(
            unknown_key.clone(),
            MethodCallReceiverKind::NamedTypeInstance {
                head: crate::TypeHead::of_declaration(&checker.defs, phantom),
            },
        );

        let mut type_defs = crate::LayeredMap::from([(
            widget,
            TypeDef {
                kind: TypeDefKind::Struct,
                name: "Widget".to_string(),
                type_params: vec![],
                bounds: crate::check::ParamBounds::default(),
                fields: HashMap::default(),
                variants: HashMap::default(),
                implicit_variant_fields: HashMap::default(),
                methods: HashMap::default(),
                doc_comment: None,
                field_order: vec![],
                is_indirect: false,
            },
        )]);

        // Populate expr_types for both spans so that validate_method_call_output_contract
        // (span-based pruner) does not wipe entries before validate_method_call_receiver_kinds_output_contract runs.
        let mut expr_types =
            HashMap::from_iter([(known_key.clone(), Ty::I64), (unknown_key.clone(), Ty::I64)]);
        let mut fn_sigs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            checker.method_call_receiver_kinds.contains_key(&known_key),
            "NamedTypeInstance entry for a type in type_defs must survive"
        );
        assert!(
            !checker
                .method_call_receiver_kinds
                .contains_key(&unknown_key),
            "NamedTypeInstance entry for a type absent from type_defs must be pruned"
        );
    }

    /// Module-qualified type names (e.g. `value.Value`) are retained even though
    /// they are not present in `type_defs` — they live in the module registry.
    #[test]
    fn validate_method_call_receiver_kinds_retains_builtin_handle_type_entries() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));

        let handle_key = SpanKey {
            start: 50,
            end: 60,
            module_idx: 0,
        };
        checker.method_call_receiver_kinds.insert(
            handle_key.clone(),
            MethodCallReceiverKind::NamedTypeInstance {
                head: crate::TypeHead::Builtin(BuiltinType::DataValue),
            },
        );

        let mut type_defs = crate::LayeredMap::new(); // empty — value.Value is not a user type
                                                      // Populate expr_types for the span so that validate_method_call_output_contract
                                                      // (span-based pruner) does not wipe the entry before the name-based validator runs.
        let mut expr_types = HashMap::from_iter([(handle_key.clone(), Ty::I64)]);
        let mut fn_sigs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            checker.method_call_receiver_kinds.contains_key(&handle_key),
            "qualified handle-type entry (contains '.') must survive validation"
        );
    }

    /// `TraitObject` entries survive when the trait is present in `trait_defs`
    /// and are pruned when the trait is absent.
    #[test]
    fn validate_method_call_receiver_kinds_prunes_unknown_trait_object_entries() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));

        let known_trait_key = SpanKey {
            start: 70,
            end: 80,
            module_idx: 0,
        };
        let unknown_trait_key = SpanKey {
            start: 90,
            end: 100,
            module_idx: 0,
        };

        checker.method_call_receiver_kinds.insert(
            known_trait_key.clone(),
            MethodCallReceiverKind::TraitObject {
                trait_name: "Greeter".to_string(),
            },
        );
        checker.method_call_receiver_kinds.insert(
            unknown_trait_key.clone(),
            MethodCallReceiverKind::TraitObject {
                trait_name: "GhostTrait".to_string(),
            },
        );

        // Seed trait_defs with only the known trait.
        checker.test_trait_def(
            "Greeter",
            TraitInfo {
                source_module: None,
                file_index: 0,
                methods: vec![],
                associated_types: vec![],
                type_params: vec![],
                bounds: ParamBounds::default(),
            },
        );

        let mut type_defs = crate::LayeredMap::new();
        // Populate expr_types for both trait spans so the span-based pruner does not
        // wipe entries before validate_method_call_receiver_kinds_output_contract runs.
        let mut expr_types = HashMap::from_iter([
            (known_trait_key.clone(), Ty::I64),
            (unknown_trait_key.clone(), Ty::I64),
        ]);
        let mut fn_sigs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            checker
                .method_call_receiver_kinds
                .contains_key(&known_trait_key),
            "TraitObject entry for a trait in trait_defs must survive"
        );
        assert!(
            !checker
                .method_call_receiver_kinds
                .contains_key(&unknown_trait_key),
            "TraitObject entry for a trait absent from trait_defs must be pruned"
        );
    }

    /// `NamedTypeInstance` entries whose `type_name` matches a generic type
    /// parameter from a function signature must survive validation — these are
    /// produced by trait-bounded type-parameter method dispatch.
    #[test]
    fn validate_method_call_receiver_kinds_retains_type_param_entries() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));

        let param_key = SpanKey {
            start: 110,
            end: 120,
            module_idx: 0,
        };
        checker.method_call_receiver_kinds.insert(
            param_key.clone(),
            MethodCallReceiverKind::NamedTypeInstance {
                head: crate::TypeHead::Param(crate::ParamHead::for_test("T")),
            },
        );

        // Populate the resolved fn_sigs map (mimicking the production path where
        // mod.rs drains self.fn_sigs via std::mem::take into resolved_fn_sigs before
        // calling validate_checker_output_contract).
        let mut fn_sigs = crate::LayeredMap::from([(
            crate::DefId::for_test("display"),
            FnSig {
                io_timeout: false,
                inferred_return: false,
                param_defaults: Vec::new(),
                impl_method: None,
                type_params: vec![crate::ParamHead::for_test("T")],
                receiver_obligations: vec![],
                default_supertraits: None,
                bounds: crate::check::ParamBounds::default(),
                param_names: vec!["item".to_string()],
                params: vec![crate::CallableParameter::borrowed(Ty::param(
                    crate::ParamHead::for_test("T"),
                ))],
                return_type: Ty::Unit,
                doc_comment: None,
                extern_symbol: None,
                requires_mutable_receiver: false,
                associated: false,
                receiver_update: crate::ReceiverUpdate::Replace,
                consumes_receiver: false,
                is_builtin_variant: false,
                variadic: false,
            },
        )]);
        let mut type_defs = crate::LayeredMap::new(); // "T" is not a user-defined type
                                                      // Populate expr_types for the span so the span-based pruner does not wipe
                                                      // the entry before validate_method_call_receiver_kinds_output_contract runs.
        let mut expr_types = HashMap::from_iter([(param_key.clone(), Ty::I64)]);
        let mut call_type_args = HashMap::default();
        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        assert!(
            checker.method_call_receiver_kinds.contains_key(&param_key),
            "NamedTypeInstance entry for a type-parameter name must survive validation"
        );
    }

    /// `validate_call_type_args_output_contract` retains entries whose span is
    /// present in `expr_types` and whose type arguments contain no inference vars.
    #[test]
    fn validate_call_type_args_output_contract_retains_valid_entries() {
        let valid_key = SpanKey {
            start: 10,
            end: 20,
            module_idx: 0,
        };
        let mut call_type_args = HashMap::from_iter([(valid_key.clone(), vec![Ty::I32, Ty::Bool])]);
        let expr_types = HashMap::from_iter([(valid_key.clone(), Ty::I32)]);

        Checker::validate_call_type_args_output_contract(&mut call_type_args, &expr_types);

        assert!(
            call_type_args.contains_key(&valid_key),
            "call_type_args entry with concrete types and a present span must survive"
        );
    }

    /// `validate_call_type_args_output_contract` prunes entries whose owning
    /// expression span is absent from the validated `expr_types` map.  An absent
    /// span means `validate_expr_output_contract` already pruned the expression
    /// (leaked inference state, cascading errors, etc.), so the side-table entry
    /// is orphaned and must not reach codegen.
    #[test]
    fn validate_call_type_args_output_contract_prunes_orphaned_entries() {
        let orphan_key = SpanKey {
            start: 30,
            end: 40,
            module_idx: 0,
        };
        let mut call_type_args = HashMap::from_iter([(orphan_key.clone(), vec![Ty::I32])]);
        // expr_types is empty — the owning expression was pruned.
        let expr_types: HashMap<SpanKey, Ty> = HashMap::default();

        Checker::validate_call_type_args_output_contract(&mut call_type_args, &expr_types);

        assert!(
            call_type_args.is_empty(),
            "orphaned call_type_args entry (span absent from expr_types) must be pruned"
        );
    }

    /// `validate_call_type_args_output_contract` prunes entries that still contain
    /// unresolved `Ty::Var` inference holes even when the owning span is present in
    /// `expr_types`.  Leaked inference state must not cross the output boundary.
    #[test]
    fn validate_call_type_args_output_contract_prunes_leaked_inference_vars() {
        let present_key = SpanKey {
            start: 50,
            end: 60,
            module_idx: 0,
        };
        let inference_var = Ty::Var(crate::ty::TypeVar(42));
        let mut call_type_args =
            HashMap::from_iter([(present_key.clone(), vec![Ty::I32, inference_var])]);
        // The span IS present in expr_types — only the inference var triggers pruning.
        let expr_types = HashMap::from_iter([(present_key.clone(), Ty::I32)]);

        Checker::validate_call_type_args_output_contract(&mut call_type_args, &expr_types);

        assert!(
            call_type_args.is_empty(),
            "call_type_args entry containing Ty::Var must be pruned even if span is present"
        );
    }

    /// Mixed scenario: one valid entry, one orphaned entry, one entry with leaked
    /// inference state — only the valid entry must survive.
    #[test]
    fn validate_call_type_args_output_contract_mixed() {
        let valid_key = SpanKey {
            start: 10,
            end: 20,
            module_idx: 0,
        };
        let orphan_key = SpanKey {
            start: 30,
            end: 40,
            module_idx: 0,
        };
        let leaked_key = SpanKey {
            start: 50,
            end: 60,
            module_idx: 0,
        };
        let inference_var = Ty::Var(crate::ty::TypeVar(7));

        let mut call_type_args = HashMap::from_iter([
            (valid_key.clone(), vec![Ty::I64]),
            (orphan_key.clone(), vec![Ty::Bool]),
            (leaked_key.clone(), vec![inference_var]),
        ]);
        // Only valid_key and leaked_key are present in expr_types.
        let expr_types =
            HashMap::from_iter([(valid_key.clone(), Ty::I64), (leaked_key.clone(), Ty::I64)]);

        Checker::validate_call_type_args_output_contract(&mut call_type_args, &expr_types);

        assert!(
            call_type_args.contains_key(&valid_key),
            "valid call_type_args entry must survive"
        );
        assert!(
            !call_type_args.contains_key(&orphan_key),
            "orphaned call_type_args entry must be pruned"
        );
        assert!(
            !call_type_args.contains_key(&leaked_key),
            "call_type_args entry with leaked inference var must be pruned"
        );
    }

    // ── validate_handle_types_no_field_overlap ─────────────────────────────────

    /// A type whose fully-qualified name appears in `module_registry.handle_types`
    /// AND has non-empty `TypeDef.fields` must be rejected and pruned from
    /// `type_defs` so the incompatible representations (opaque-handle path
    /// vs struct-layout path) can never both reach codegen.
    #[test]
    fn validate_handle_types_no_field_overlap_rejects_overlap() {
        let mut module_registry = ModuleRegistry::new(vec![]);
        module_registry.insert_handle_type_for_test("fake.Handle".to_string());
        let mut checker = Checker::new(module_registry);

        // "fake.Handle" is the qualified key in type_defs — exactly as
        // register_qualified_type_alias would produce — and has non-empty fields.
        let mut type_defs = crate::LayeredMap::from([(
            checker_nominal(&mut checker, "fake.Handle"),
            TypeDef {
                kind: TypeDefKind::Struct,
                name: "fake.Handle".to_string(),
                type_params: vec![],
                bounds: crate::check::ParamBounds::default(),
                fields: HashMap::from_iter([("fd".to_string(), Ty::I32)]),
                variants: HashMap::default(),
                implicit_variant_fields: HashMap::default(),
                methods: HashMap::default(),
                doc_comment: None,
                field_order: vec![],
                is_indirect: false,
            },
        )]);

        checker.validate_handle_types_no_field_overlap(&mut type_defs);

        assert!(
            type_defs.is_empty(),
            "conflicting type must be pruned from type_defs"
        );
        let overlap_errors: Vec<_> = checker
            .errors
            .iter()
            .filter(|e| e.kind == TypeErrorKind::CheckerInvariant)
            .collect();
        assert_eq!(
            overlap_errors.len(),
            1,
            "exactly one CheckerInvariant error must be emitted for the overlap: {:?}",
            checker.errors
        );
        assert!(
            overlap_errors[0].message.contains("fake.Handle"),
            "error message must name the conflicting type"
        );
    }

    /// A user-defined type whose unqualified name coincidentally matches the
    /// short name of a stdlib handle type must NOT trigger the overlap check,
    /// because `module_registry.is_handle_type` requires a fully-qualified name
    /// (e.g. `"tls.TlsStream"`) and `type_defs` keys for user types are bare
    /// (e.g. `"TlsStream"`).
    ///
    /// A fieldless qualified entry for the same type must survive as well.
    #[test]
    fn validate_handle_types_no_field_overlap_survives_unqualified_user_type() {
        let mut module_registry = ModuleRegistry::new(vec![]);
        module_registry.insert_handle_type_for_test("tls.TlsStream".to_string());
        let mut checker = Checker::new(module_registry);

        let mut type_defs = crate::LayeredMap::from([
            // User type whose unqualified name matches the handle short name — must survive.
            (
                checker_nominal(&mut checker, "TlsStream"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "TlsStream".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([("fd".to_string(), Ty::I32)]),
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
            // Fieldless qualified alias for the actual handle type — also must survive.
            (
                checker_nominal(&mut checker, "tls.TlsStream"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "tls.TlsStream".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::default(), // fieldless — not a conflict
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
        ]);

        checker.validate_handle_types_no_field_overlap(&mut type_defs);

        assert_eq!(
            type_defs.len(),
            2,
            "both entries must survive: no overlap between unqualified user key and qualified handle name"
        );
        assert!(
            checker.errors.is_empty(),
            "no errors must be emitted: {:?}",
            checker.errors
        );
    }
    #[test]
    fn validate_checker_output_contract_prunes_handle_type_field_overlap_via_public_entry() {
        let mut module_registry = ModuleRegistry::new(vec![]);
        module_registry.insert_handle_type_for_test("fake.Handle".to_string());
        let mut checker = Checker::new(module_registry);

        // Seed type_defs with both the bare name and qualified alias, simulating
        // what the checker's registration pipeline would produce:
        // - "Handle" from register_type_decl
        // - "fake.Handle" from register_qualified_type_alias with fields
        let mut type_defs = crate::LayeredMap::from([
            (
                checker_nominal(&mut checker, "Handle"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "Handle".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([("fd".to_string(), Ty::I32)]),
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
            (
                checker_nominal(&mut checker, "fake.Handle"),
                TypeDef {
                    kind: TypeDefKind::Struct,
                    name: "fake.Handle".to_string(),
                    type_params: vec![],
                    bounds: crate::check::ParamBounds::default(),
                    fields: HashMap::from_iter([("fd".to_string(), Ty::I32)]),
                    variants: HashMap::default(),
                    implicit_variant_fields: HashMap::default(),
                    methods: HashMap::default(),
                    doc_comment: None,
                    field_order: vec![],
                    is_indirect: false,
                },
            ),
        ]);

        let mut expr_types = HashMap::default();
        let mut fn_sigs = crate::LayeredMap::new();
        let mut call_type_args = HashMap::default();

        let mut record_init_type_args = HashMap::default();
        checker.validate_checker_output_contract(
            &mut expr_types,
            &mut type_defs,
            &mut fn_sigs,
            &mut call_type_args,
            &mut record_init_type_args,
        );

        // The field-bearing handle declaration is pruned from type_defs.
        assert!(
            !type_defs.contains_key(&checker_nominal(&mut checker, "fake.Handle")),
            "qualified handle-type key with fields must be pruned from type_defs"
        );

        // Exactly one CheckerInvariant diagnostic must be reported.
        let overlap_errors: Vec<_> = checker
            .errors
            .iter()
            .filter(|e| e.kind == TypeErrorKind::CheckerInvariant)
            .collect();
        assert_eq!(
            overlap_errors.len(),
            1,
            "exactly one overlap error must be emitted via the public contract entry: {:?}",
            checker.errors
        );
        assert!(
            overlap_errors[0].message.contains("fake.Handle"),
            "error message must name the conflicting type"
        );
    }

    // ── validate_lowering_facts_output_contract ────────────────────────────────

    /// Well-formed facts whose spans exist in `expr_types` must survive.
    #[test]
    fn lowering_facts_output_contract_retains_valid_facts() {
        use crate::lowering_facts::{
            DropKind, HashSetAbi, HashSetElementType, LoweringFact, LoweringKind,
        };
        let key = SpanKey {
            start: 1,
            end: 5,
            module_idx: 0,
        };
        let mut facts = HashMap::from_iter([(
            key.clone(),
            LoweringFact {
                kind: LoweringKind::HashSet,
                element_type: HashSetElementType::I64,
                abi_variant: HashSetAbi::Int64,
                drop_kind: DropKind::HashSetFree,
            },
        )]);
        let expr_types = HashMap::from_iter([(key.clone(), Ty::Bool)]);
        validate_lowering_facts_output_contract(&mut facts, &expr_types);
        assert!(
            facts.contains_key(&key),
            "a well-formed fact with a present span must survive the contract check"
        );
    }

    /// A fact whose span has been pruned from `expr_types` (orphaned) must be
    /// dropped so downstream codegen cannot observe a fact without a resolved
    /// expression type.
    #[test]
    fn lowering_facts_output_contract_prunes_orphaned_facts() {
        use crate::lowering_facts::{
            DropKind, HashSetAbi, HashSetElementType, LoweringFact, LoweringKind,
        };
        let key = SpanKey {
            start: 10,
            end: 20,
            module_idx: 0,
        };
        let mut facts = HashMap::from_iter([(
            key.clone(),
            LoweringFact {
                kind: LoweringKind::HashSet,
                element_type: HashSetElementType::Str,
                abi_variant: HashSetAbi::String,
                drop_kind: DropKind::HashSetFree,
            },
        )]);
        // Span is absent from expr_types — simulates the expression being pruned
        // by validate_expr_output_contract due to a leaked inference variable.
        let expr_types: HashMap<SpanKey, Ty> = HashMap::default();
        validate_lowering_facts_output_contract(&mut facts, &expr_types);
        assert!(
            facts.is_empty(),
            "orphaned lowering fact (span absent from expr_types) must be pruned"
        );
    }

    /// An internally inconsistent fact (`element_type` / `abi_variant` mismatch)
    /// must be pruned even if its span exists in `expr_types`.
    #[test]
    fn lowering_facts_output_contract_prunes_inconsistent_facts() {
        use crate::lowering_facts::{
            DropKind, HashSetAbi, HashSetElementType, LoweringFact, LoweringKind,
        };
        let key = SpanKey {
            start: 30,
            end: 40,
            module_idx: 0,
        };
        let mut facts = HashMap::from_iter([(
            key.clone(),
            // Intentionally wrong pairing: Str element with Int64 ABI.
            LoweringFact {
                kind: LoweringKind::HashSet,
                element_type: HashSetElementType::Str,
                abi_variant: HashSetAbi::Int64,
                drop_kind: DropKind::HashSetFree,
            },
        )]);
        let expr_types = HashMap::from_iter([(key.clone(), Ty::Bool)]);
        validate_lowering_facts_output_contract(&mut facts, &expr_types);
        assert!(
            facts.is_empty(),
            "internally inconsistent fact (Str/Int64 mismatch) must be pruned"
        );
    }

    // ── Layout computation tests (C-2c) ────────────────────────────────────────

    /// Helper: build a minimal Copy record `TypeDef`.
    fn make_record(name: &str, fields: Vec<(&str, Ty)>) -> TypeDef {
        let field_order: Vec<String> = fields.iter().map(|(n, _)| n.to_string()).collect();
        TypeDef {
            kind: TypeDefKind::Record,
            name: name.to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: fields
                .into_iter()
                .map(|(n, t)| (n.to_string(), t))
                .collect(),
            field_order,
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            is_indirect: false,
        }
    }

    fn make_generic_record(name: &str, params: Vec<&str>, fields: Vec<(&str, Ty)>) -> TypeDef {
        let mut td = make_record(name, fields);
        td.type_params = params.into_iter().map(crate::ParamHead::for_test).collect();
        td
    }

    #[test]
    fn primitive_copy_layout_bool_is_1_1() {
        assert_eq!(
            primitive_copy_layout(&Ty::Bool, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((1, 1))
        );
    }

    #[test]
    fn primitive_copy_layout_i8_u8_is_1_1() {
        assert_eq!(
            primitive_copy_layout(&Ty::I8, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((1, 1))
        );
        assert_eq!(
            primitive_copy_layout(&Ty::U8, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((1, 1))
        );
    }

    #[test]
    fn primitive_copy_layout_i16_u16_is_2_2() {
        assert_eq!(
            primitive_copy_layout(&Ty::I16, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((2, 2))
        );
        assert_eq!(
            primitive_copy_layout(&Ty::U16, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((2, 2))
        );
    }

    #[test]
    fn primitive_copy_layout_i32_u32_char_is_4_4() {
        assert_eq!(
            primitive_copy_layout(&Ty::I32, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((4, 4))
        );
        assert_eq!(
            primitive_copy_layout(&Ty::U32, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((4, 4))
        );
        assert_eq!(
            primitive_copy_layout(&Ty::Char, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((4, 4))
        );
    }

    #[test]
    fn primitive_copy_layout_i64_u64_duration_is_8_8() {
        assert_eq!(
            primitive_copy_layout(&Ty::I64, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((8, 8))
        );
        assert_eq!(
            primitive_copy_layout(&Ty::U64, TypeDefView::for_test(&crate::LayeredMap::new())),
            Some((8, 8))
        );
        assert_eq!(
            primitive_copy_layout(
                &Ty::Duration,
                TypeDefView::for_test(&crate::LayeredMap::new())
            ),
            Some((8, 8))
        );
    }

    #[test]
    fn identity_aggregate_layouts_are_fixed() {
        let node_id = Ty::builtin_named(BuiltinType::NodeId, vec![]);
        let location = Ty::builtin_named(BuiltinType::Location, vec![]);
        let type_defs = crate::LayeredMap::new();

        assert_eq!(
            primitive_copy_layout(&node_id, TypeDefView::for_test(&type_defs)),
            Some((16, 8))
        );
        assert_eq!(
            primitive_copy_layout(&location, TypeDefView::for_test(&type_defs)),
            Some((32, 8))
        );
    }

    #[test]
    fn primitive_copy_layout_string_returns_none() {
        // String is heap-managed; not a fixed-layout Copy type. The hash-key
        // Its payload requires a clone rather than a bit copy.
        // blob — `primitive_copy_layout` stays the Copy authority.
        assert_eq!(
            primitive_copy_layout(
                &Ty::String,
                TypeDefView::for_test(&crate::LayeredMap::new())
            ),
            None
        );
    }

    #[test]
    fn primitive_copy_layout_substitutes_generic_record_args() {
        let type_defs = crate::LayeredMap::from([
            (
                crate::NominalId::for_test("Wrap"),
                make_generic_record(
                    "Wrap",
                    vec!["T"],
                    vec![("v", Ty::param(crate::ParamHead::for_test("T")))],
                ),
            ),
            (
                crate::NominalId::for_test("Pair"),
                make_generic_record(
                    "Pair",
                    vec!["A", "B"],
                    vec![
                        ("a", Ty::param(crate::ParamHead::for_test("A"))),
                        ("b", Ty::param(crate::ParamHead::for_test("B"))),
                    ],
                ),
            ),
            (
                crate::NominalId::for_test("Point"),
                make_record("Point", vec![("x", Ty::I64), ("y", Ty::I64)]),
            ),
            (
                crate::NominalId::for_test("Holder"),
                make_generic_record(
                    "Holder",
                    vec!["T"],
                    vec![("value", Ty::param(crate::ParamHead::for_test("T")))],
                ),
            ),
        ]);

        let wrap_i64 = Ty::named_for_test("Wrap", vec![Ty::I64]);
        let pair_i64 = Ty::named_for_test("Pair", vec![Ty::I64, Ty::I64]);
        let holder_point = Ty::named_for_test("Holder", vec![Ty::named_for_test("Point", vec![])]);
        let nested_wrap = Ty::named_for_test("Wrap", vec![wrap_i64.clone()]);

        assert_eq!(
            primitive_copy_layout(&wrap_i64, TypeDefView::for_test(&type_defs)),
            Some((8, 8))
        );
        assert_eq!(
            primitive_copy_layout(&pair_i64, TypeDefView::for_test(&type_defs)),
            Some((16, 8))
        );
        assert_eq!(
            primitive_copy_layout(&holder_point, TypeDefView::for_test(&type_defs)),
            Some((16, 8))
        );
        assert_eq!(
            primitive_copy_layout(&nested_wrap, TypeDefView::for_test(&type_defs)),
            Some((8, 8))
        );
    }

    #[test]
    fn tuple_record_constructor_signature_uses_exact_owner() {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let pair = TypeDef {
            kind: TypeDefKind::Record,
            name: "Pair".to_string(),
            type_params: Vec::new(),
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::default(),
            field_order: Vec::new(),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            is_indirect: false,
        };
        checker.test_fn_sig(
            "left.Pair",
            FnSig {
                params: vec![crate::CallableParameter::borrowed(Ty::I64)],
                return_type: Ty::named_for_test("left.Pair", Vec::new()),
                ..FnSig::default()
            },
        );
        // A legacy bare constructor entry is present too. Before exact
        // matching, `right.Pair` could reach it through the short-name path.
        checker.test_fn_sig(
            "Pair",
            FnSig {
                params: vec![crate::CallableParameter::borrowed(Ty::Bool)],
                return_type: Ty::named_for_test("left.Pair", Vec::new()),
                ..FnSig::default()
            },
        );
        assert_eq!(
            checker.tuple_record_constructor_fields(
                checker.test_named("left.Pair", vec![]).head().unwrap(),
                &pair
            ),
            vec![Ty::I64],
            "the owning package's tuple constructor remains discoverable"
        );
        assert!(
            checker
                .tuple_record_constructor_fields(
                    checker.test_named("right.Pair", vec![]).head().unwrap(),
                    &pair
                )
                .is_empty(),
            "a same-leaf foreign constructor cannot supply left.Pair's layout"
        );
    }
}
