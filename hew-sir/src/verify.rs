use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet};

use crate::ownership::TypeFactTable;
use crate::{
    AggregateShapeId, AggregateShapeRef, BindingTarget, BlockId, CallableId, CallableInstance,
    GenericTemplateId, SemAggregateShape, SemCallConv, SemCallable, SemCallableKind, SemFunction,
    SemGenericTemplate, SemModule, SemOp, SemOpKind, SemParamPassing, SemTerminator,
    SemVariantShape, SirInstanceKey, UseSite, ValueId, VariantShapeId,
};
use crate::{OpId, OwnKind};
use hew_types::ResolvedTy;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SirDiagnosticKind {
    /// A source linear owner remains at a normal scope exit or replacement.
    UnconsumedLinear {
        binding: Option<String>,
        /// The instantiation the exit belongs to, for a generic body, such
        /// as `Result<Txn, string>.ok`.
        within: Option<String>,
        /// The value still owned, when no binding names it.
        temporary: Option<ValueId>,
        span: std::ops::Range<usize>,
        source_origin: crate::FunctionSourceOrigin,
    },
    /// An abandonment action moves its receiver whole.
    AbandonMovesSelf {
        method: String,
        span: std::ops::Range<usize>,
        source_origin: crate::FunctionSourceOrigin,
    },
    /// A consuming method, close or abandonment action reaches a normal exit
    /// with a linear field of its receiver unconsumed.
    UnconsumedLinearField {
        /// The receiver's type, as instantiated.
        owner: String,
        field: String,
        method: String,
        span: std::ops::Range<usize>,
        source_origin: crate::FunctionSourceOrigin,
    },
    /// A consuming method of a linear type releases a binding that may hold
    /// its receiver or another linear value.
    ReceiverAmbiguous {
        binding: Option<String>,
        span: std::ops::Range<usize>,
        source_origin: crate::FunctionSourceOrigin,
    },
    DuplicateFunctionName(String),
    DuplicateFunctionDeclaration(String),
    DuplicateCallableId(CallableId),
    DuplicateCallableDeclaration(String),
    DuplicateCallableInstance(String),
    DuplicateCallableSymbol(String),
    DuplicateGenericTemplate(String),
    InvalidGenericTemplate {
        template: String,
        reason: String,
    },
    InvalidCallable {
        callable: CallableId,
        reason: String,
    },
    InvalidStructuralRendering {
        ty: ResolvedTy,
        reason: String,
    },
    InvalidAggregateShape {
        shape: AggregateShapeId,
        reason: String,
    },
    InvalidResourceType {
        ty: ResolvedTy,
        reason: String,
    },
    InvalidCollectionType {
        ty: ResolvedTy,
        reason: String,
    },
    InvalidValueCapability {
        ty: ResolvedTy,
        capability: hew_types::ValueCapability,
        reason: String,
    },
    InvalidVariantShape {
        shape: VariantShapeId,
        reason: String,
    },
    InvalidVtable {
        vtable: crate::SemVtableId,
        reason: String,
    },
    InvalidRootCallable {
        callable: CallableId,
        reason: String,
    },
    /// `entry_callable` is an executable-program boundary, not merely one of
    /// the source roots.  Keep its source identity and ABI rule separate from
    /// the general root-unit table invariant so a malformed entry cannot
    /// silently become an arbitrary callable during SIR → MIR lowering.
    InvalidEntryCallable {
        callable: CallableId,
        reason: String,
    },
    MissingFunctionCallable {
        declaration: String,
    },
    FunctionCallableMismatch {
        callable: CallableId,
        reason: String,
    },
    UnknownCallable {
        op: OpId,
        callee: CallableId,
    },
    MissingEntry(BlockId),
    EntryBlockArgs {
        entry: BlockId,
        actual: usize,
    },
    /// SIR block IDs are vector positions as well as CFG identities at the
    /// raw-MIR realization boundary.  Keep that representation invariant
    /// explicit so consumers may safely index a verified function by ID.
    NonCanonicalBlockOrder {
        expected: BlockId,
        actual: BlockId,
    },
    DuplicateBlock(BlockId),
    UnknownBlock(BlockId),
    EdgeArity {
        from: BlockId,
        to: BlockId,
        expected: usize,
        actual: usize,
    },
    EdgeType {
        from: BlockId,
        to: BlockId,
        argument: usize,
        expected: String,
        actual: String,
    },
    DuplicateValue(ValueId),
    DuplicateOp(OpId),
    InvalidResultArity {
        op: OpId,
        actual: usize,
    },
    InvalidCallResultArity {
        op: OpId,
        callee: CallableId,
        expected: usize,
        actual: usize,
    },
    InvalidConstType {
        op: OpId,
        expected: &'static str,
        actual: String,
    },
    InvalidCast {
        op: OpId,
        reason: String,
    },
    InvalidOperation {
        op: OpId,
        reason: String,
    },
    /// A value definition whose §1.2 ownership kind is not the one the class
    /// table gives its type, or whose type §1.1 cannot class at all. The kind
    /// is a pure function of the type, so a definition that says otherwise is
    /// a fact no later phase can trust.
    OwnershipKind {
        value: ValueId,
        reason: String,
    },
    /// An owned SSA obligation is unavailable at a use, overwritten by a new
    /// dynamic definition, or left live at an exit.
    OwnershipLifetime {
        block: BlockId,
        value: ValueId,
        reason: &'static str,
    },
    /// Local storage activity, content availability or cleanup is invalid.
    PlaceLifetime {
        block: BlockId,
        place: crate::PlaceId,
        reason: &'static str,
    },
    /// The function-owned fault must be present at propagation and cannot be lost.
    FaultLifetime {
        block: BlockId,
        reason: &'static str,
    },
    /// Call results must be forwarded through that call's normal edge (any
    /// resume edge of a suspension); the continuation uses its block
    /// argument, never the edge-local definition.
    InvalidCallResultUse {
        value: ValueId,
        definition: BlockId,
        use_block: BlockId,
    },
    /// A source binding naming a value or place this body never defines. §1.6
    /// reads the table to tell a user-facing wall from an internal error, so a
    /// row it cannot resolve would silently drop the user's name.
    UnknownBinding {
        name: String,
        target: BindingTarget,
    },
    /// A terminator kind this relation table states no rule for. The
    /// counterpart of [`SirDiagnosticKind::InvalidOperation`]'s
    /// outside-the-table arm: a terminator nothing checks is refused, not
    /// admitted.
    InvalidTerminator {
        reason: String,
    },
    BranchConditionType {
        value: ValueId,
        actual: String,
    },
    ReturnType {
        expected: String,
        actual: Option<String>,
    },
    /// Unit-returning SIR functions use a zero-value `Return`; the initial
    /// value domain intentionally has no unit SSA carrier.
    UnitReturnValue {
        value: ValueId,
    },
    UndefinedValue(ValueId),
    NonDominatingUse {
        value: ValueId,
        definition: BlockId,
        use_block: BlockId,
    },
    UseBeforeDefinition {
        value: ValueId,
        block: BlockId,
    },
    /// A CFG rewrite made a formerly executable block unreachable even though
    /// discarding that region is not yet semantically safe.
    UnsafeCfgDiscard {
        block: BlockId,
        reason: CfgDiscardSafetyReason,
    },
}

/// The fail-closed reasons a CFG rewrite may not discard a reachable region.
///
/// Each reason is a concrete verifier row rather than a prose precondition on
/// the optimizer, so widening the ownership domain cannot silently make an
/// existing CFG rewrite unsound.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CfgDiscardSafetyReason {
    /// An operation in the discarded region may transfer control to a
    /// language-visible trap.
    MayTrap { op: OpId },
    /// A discarded terminator can directly trap or select a checked-arithmetic
    /// failure edge.
    MayTrapTerminator,
    /// A block argument or operation result is not proven to be a no-drop
    /// value in the currently admitted SIR value domain.
    DropObligationValue { value: ValueId },
    /// A move or consume in the discarded region transfers or discharges an
    /// ownership obligation.
    DropObligationUse { site: UseSite },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SirDiagnostic {
    /// Display name of the function the finding is about, or `<module>` for
    /// a module-level finding.
    pub function: String,
    /// The callable the finding is about; the identity consumers join on.
    /// `None` for a module-level finding.
    pub callable: Option<CallableId>,
    pub kind: SirDiagnosticKind,
}

#[derive(Debug)]
pub(crate) struct CallableContext<'a> {
    defs: &'a hew_types::DefTable,
    by_id: BTreeMap<CallableId, &'a SemCallable>,
    closures: &'a [crate::SemClosure],
    callable_specializations: &'a [Vec<ResolvedTy>],
    actors: &'a [crate::SemActor],
    supervisors: &'a [crate::SemSupervisor],
    vtables: &'a [crate::SemVtable],
    offloads: &'a [crate::ExternSignature],
    release_effects: &'a BTreeMap<ResolvedTy, crate::TypeReleaseEffects>,
}

/// Index an already-verified module's callable table.
///
/// [`verify_callable_table`] both validates and indexes; a pass that has
/// already run [`verify_module`] over the same callables needs only the index,
/// and building it here lets that pass hold the table while it mutates the
/// module's bodies.
#[allow(
    clippy::too_many_arguments,
    reason = "independent module tables stay borrowed while passes mutate bodies"
)]
pub(crate) fn callable_context<'a>(
    defs: &'a hew_types::DefTable,
    callables: &'a [SemCallable],
    closures: &'a [crate::SemClosure],
    callable_specializations: &'a [Vec<ResolvedTy>],
    actors: &'a [crate::SemActor],
    supervisors: &'a [crate::SemSupervisor],
    vtables: &'a [crate::SemVtable],
    offloads: &'a [crate::ExternSignature],
    release_effects: &'a BTreeMap<ResolvedTy, crate::TypeReleaseEffects>,
) -> CallableContext<'a> {
    CallableContext {
        defs,
        closures,
        callable_specializations,
        actors,
        supervisors,
        vtables,
        offloads,
        release_effects,
        by_id: callables
            .iter()
            .map(|callable| (callable.id, callable))
            .collect(),
    }
}

impl<'a> CallableContext<'a> {
    fn callable(&self, id: CallableId) -> Option<&'a SemCallable> {
        self.by_id.get(&id).copied()
    }

    fn vtable(&self, id: crate::SemVtableId) -> Option<&'a crate::SemVtable> {
        self.vtables
            .get(usize::try_from(id.0).ok()?)
            .filter(|vtable| vtable.id == id)
    }

    /// Every published table that erases into `dyn_ty`.
    fn vtables_for(&self, dyn_ty: &ResolvedTy) -> impl Iterator<Item = &'a crate::SemVtable> {
        let dyn_ty = dyn_ty.clone();
        self.vtables
            .iter()
            .filter(move |vtable| vtable.dyn_ty == dyn_ty)
    }

    /// The ABI slot of one parameter of `id`, when the table names it.
    fn param_passing(&self, id: CallableId, index: usize) -> Option<SemParamPassing> {
        self.callable(id)
            .and_then(|callable| callable.signature.params.get(index))
            .map(|param| param.passing)
    }
}

/// The source name of a generic body's instantiation: its receiver type and
/// method, or its function name. `None` for a monomorphic body.
fn generic_instance_name(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    callable: Option<&crate::SemCallable>,
) -> Option<String> {
    if !matches!(callable?.instance, crate::CallableInstance::Generic(_)) {
        return None;
    }
    let name = defs.name(function.declaration);
    let receiver = function
        .params
        .first()
        .filter(|_| {
            function
                .bindings
                .iter()
                .any(|binding| binding.name == "self")
        })
        .map(|param| param.ty.user_facing().to_string());
    Some(receiver.map_or_else(|| name.to_string(), |ty| format!("{ty}.{name}")))
}

fn verify_aggregate_shapes(module: &SemModule, diagnostics: &mut Vec<SirDiagnostic>) {
    let mut types = HashSet::default();
    let mut instances = HashSet::default();
    for (index, shape) in module.aggregate_shapes.iter().enumerate() {
        let expected =
            AggregateShapeId(u32::try_from(index).expect("SIR aggregate shape count exceeds u32"));
        let mut refuse = |reason| {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidAggregateShape {
                shape: shape.id,
                reason,
            }));
        };
        if shape.id != expected {
            refuse(format!(
                "non-canonical table position: expected {}, found {}",
                expected.0, shape.id.0
            ));
        }
        let carries_instance = match &shape.instance {
            Some(instance) => {
                shape.aggregate_ty.nominal_instance(&module.defs).as_ref() == Some(instance)
                    || matches!(
                        &shape.aggregate_ty,
                        ResolvedTy::Named { head: head @ hew_types::TypeHead::Builtin(_), args, .. }
                            if instance.args == *args
                                && module.defs.path(instance.nominal.declaration())
                                    == head.registry_key()
                    )
            }
            None => hew_types::range_value::fields(&shape.aggregate_ty).is_some(),
        };
        if !carries_instance {
            refuse(format!(
                "concrete type `{}` does not carry the descriptor's nominal instance",
                shape.aggregate_ty.user_facing()
            ));
        }
        if !types.insert(shape.aggregate_ty.clone()) {
            refuse(format!(
                "concrete type `{}` has more than one descriptor",
                shape.aggregate_ty.user_facing()
            ));
        }
        if let Some(instance) = &shape.instance {
            if !instances.insert(instance.clone()) {
                refuse(format!(
                    "nominal instance `{}` has more than one descriptor ({:?})",
                    shape.aggregate_ty.user_facing(),
                    shape.aggregate_ty
                ));
            }
        }
        let mut names = HashSet::default();
        if shape.fields.iter().any(|field| !names.insert(&field.name)) {
            refuse("descriptor repeats a field name".to_string());
        }
        if crate::OwnKind::of_ty(&shape.aggregate_ty, &module.type_facts).is_err() {
            refuse(format!(
                "concrete type `{}` has no exact ownership facts",
                shape.aggregate_ty.user_facing()
            ));
        }
        if let Err(reason) = crate::aggregate_field_recipes(
            AggregateShapeRef::Record(shape.id),
            &shape.aggregate_ty,
            &module.aggregate_shapes,
            &module.type_facts,
        ) {
            refuse(reason);
        }
    }
}

fn verify_variant_shapes(module: &SemModule, diagnostics: &mut Vec<SirDiagnostic>) {
    let mut types = HashSet::default();
    for (index, shape) in module.variant_shapes.iter().enumerate() {
        let expected =
            VariantShapeId(u32::try_from(index).expect("SIR variant shape count exceeds u32"));
        let mut refuse = |reason| {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidVariantShape {
                shape: shape.id,
                reason,
            }));
        };
        if shape.id != expected {
            refuse(format!(
                "non-canonical table position: expected {}, found {}",
                expected.0, shape.id.0
            ));
        }
        if !matches!(shape.enum_ty, ResolvedTy::Named { .. }) {
            refuse(format!(
                "variant descriptor type `{}` is not an exact enum instance",
                shape.enum_ty.user_facing()
            ));
        }
        if !types.insert(shape.enum_ty.clone()) {
            refuse(format!(
                "concrete type `{}` has more than one variant descriptor",
                shape.enum_ty.user_facing()
            ));
        }
        match crate::lower::runtime_variant_tags(&shape.enum_ty, &shape.variants) {
            Ok(expected_tags) if shape.runtime_tags != expected_tags => {
                refuse("runtime role tags differ from the exact enum descriptor".to_string());
            }
            Err(reason) => refuse(reason.to_string()),
            Ok(_) => {}
        }
        let mut variant_names = HashSet::default();
        for variant in &shape.variants {
            if variant.kind == crate::SemVariantKind::UnknownWire
                && !matches!(variant.fields.as_slice(), [field] if field.ty == ResolvedTy::Bytes)
            {
                refuse("unknown wire case must own its binary value".into());
            }
            if variant.kind == crate::SemVariantKind::Unit && !variant.fields.is_empty() {
                refuse(format!(
                    "unit variant `{}` carries payload fields",
                    variant.name
                ));
            }
            if !variant_names.insert(&variant.name) {
                refuse("descriptor repeats a variant name".to_string());
            }
            let mut field_names = HashSet::default();
            if variant
                .fields
                .iter()
                .any(|field| !field_names.insert(&field.name))
            {
                refuse(format!("variant `{}` repeats a field name", variant.name));
            }
        }
        if crate::OwnKind::of_ty(&shape.enum_ty, &module.type_facts).is_err() {
            refuse(format!(
                "concrete type `{}` has no exact ownership facts",
                shape.enum_ty.user_facing()
            ));
        }
        for variant in 0..shape.variants.len() {
            let Ok(variant) = u32::try_from(variant) else {
                refuse("variant count exceeds the module-local ID range".to_string());
                break;
            };
            if let Err(reason) = crate::variant_field_recipes(
                shape.id,
                variant,
                &shape.enum_ty,
                &module.variant_shapes,
                &module.type_facts,
            ) {
                refuse(reason);
            }
        }
    }
}

/// Per-function control-flow and ownership facts retained by successful verification.
/// Every analysis describes the same immutable checked body.
#[derive(Debug, Clone)]
pub struct CheckedFunction {
    cfg: crate::CfgIndex,
    places: crate::PlacePlan,
    lifetimes: crate::PlaceLifetimes,
}

impl CheckedFunction {
    /// Structural control flow of this checked body, before any later rewrites.
    /// Ownership feasibility remains part of [`Self::place_lifetimes`].
    #[must_use]
    pub fn cfg(&self) -> &crate::CfgIndex {
        &self.cfg
    }

    #[must_use]
    pub fn place_plan(&self) -> &crate::PlacePlan {
        &self.places
    }

    #[must_use]
    pub fn place_lifetimes(&self) -> &crate::PlaceLifetimes {
        &self.lifetimes
    }
}

/// A module accepted by every semantic context and function check.
/// The immutable input borrow keeps its analyzes tied to the checked revision.
#[derive(Debug)]
pub struct CheckedModule<'a> {
    module: &'a SemModule,
    functions: Cow<'a, BTreeMap<CallableId, CheckedFunction>>,
}

/// A lowering with any verification already needed for source diagnostics.
/// Only immutable access is available until the driver accepts or discards
/// the checks, so they cannot outlive the bodies that produced them.
#[derive(Debug)]
pub struct PendingModule {
    lowered: crate::LoweredModule,
    checks: Option<BodyCertificates>,
}

#[derive(Debug, Default)]
struct BodyCertificates {
    functions: BTreeMap<CallableId, CheckedFunction>,
    diagnostics: Vec<SirDiagnostic>,
}

impl PendingModule {
    pub(crate) fn new(mut lowered: crate::LoweredModule) -> Self {
        let module = &lowered.module;
        let checks = crate::lower::has_lifetime_refusal_candidates(module).then(|| {
            let checks = check_lowering(module);
            lowered.lifetime_refusals =
                crate::lower::lifetime_refusals(module, &module.debug, &checks.functions)
                    .map(|(_, refusal)| refusal)
                    .collect();
            checks
        });
        Self { lowered, checks }
    }

    #[must_use]
    pub fn lowered(&self) -> &crate::LoweredModule {
        &self.lowered
    }

    pub(crate) fn into_lowered(self) -> crate::LoweredModule {
        self.lowered
    }

    /// Complete verification, reusing checks made for source diagnostics.
    ///
    /// # Errors
    /// Returns all semantic diagnostics for the lowered module.
    pub fn verify(self) -> Result<VerifiedModule, Vec<SirDiagnostic>> {
        let Some(checks) = self.checks else {
            return VerifiedModule::new(self.lowered);
        };
        if checks.diagnostics.is_empty() {
            Ok(VerifiedModule {
                lowered: self.lowered,
                functions: checks.functions,
            })
        } else {
            Err(checks.diagnostics)
        }
    }
}

/// Immutable semantic output retaining the control-flow and ownership certificates
/// produced by its final verification.
#[derive(Debug)]
pub struct VerifiedModule {
    lowered: crate::LoweredModule,
    functions: BTreeMap<CallableId, CheckedFunction>,
}

impl VerifiedModule {
    /// Verify a lowered module and retain the resulting ownership facts.
    ///
    /// # Errors
    /// Returns all semantic diagnostics for the input module.
    pub fn new(lowered: crate::LoweredModule) -> Result<Self, Vec<SirDiagnostic>> {
        let functions = check_module(&lowered.module)?.functions.into_owned();
        Ok(Self { lowered, functions })
    }

    /// Optimize the checked bodies and refresh their certificates. The CFG
    /// rewrites preserve the declarations, type facts and resource contracts.
    ///
    /// # Errors
    /// Returns semantic diagnostics if a rewritten body fails verification.
    pub fn optimize(mut self) -> Result<Self, Vec<SirDiagnostic>> {
        let module = &mut self.lowered.module;
        crate::optimize::optimize_functions(module, &mut self.functions)?;
        // The module tables are immutable throughout optimization. Recheck
        // references in the final bodies, and deferred calls even in callers
        // left untouched, since an action can call a rewritten body.
        let mut diagnostics = Vec::new();
        for function in &module.functions {
            verify_required_value_capabilities(module, function, &mut diagnostics);
            verify_constant_references(module, function, &mut diagnostics);
            check_deferred_calls(module, function, &self.functions, &mut diagnostics);
        }
        if !diagnostics.is_empty() {
            return Err(diagnostics);
        }
        Ok(self)
    }

    #[must_use]
    pub fn lowered(&self) -> &crate::LoweredModule {
        &self.lowered
    }

    /// Borrow the checked body and its original certificates together.
    #[must_use]
    pub fn checked(&self) -> CheckedModule<'_> {
        CheckedModule {
            module: &self.lowered.module,
            functions: Cow::Borrowed(&self.functions),
        }
    }

    /// Relinquish verification before changing semantic operations or control flow.
    #[must_use]
    pub fn into_lowered(self) -> crate::LoweredModule {
        self.lowered
    }

    /// Add coverage metadata without changing bodies, places or their lifetimes.
    ///
    /// # Panics
    /// Panics if a module contains more than `u32::MAX` coverage counters.
    pub fn instrument_coverage(&mut self) -> &crate::CoveragePlan {
        self.lowered.module.instrument_coverage();
        &self.lowered.module.coverage
    }
}

impl<'a> CheckedModule<'a> {
    #[must_use]
    pub fn module(&self) -> &'a SemModule {
        self.module
    }

    /// Analysis for a concrete body, identified by its semantic callable.
    #[must_use]
    pub fn function(&self, callable: CallableId) -> Option<&CheckedFunction> {
        self.functions.get(&callable)
    }
}

#[must_use]
pub fn verify_module(module: &SemModule) -> Vec<SirDiagnostic> {
    check_module(module).err().unwrap_or_default()
}

/// Analyze reachable lifetimes for all functions in `module` without gating
/// on unrelated verification checks. Used by generator `Send` refusal checking.
#[must_use]
pub(crate) fn analyze_module_lifetimes(
    module: &SemModule,
) -> BTreeMap<CallableId, CheckedFunction> {
    let mut diagnostics = Vec::new();
    let callables = verify_callable_table(module, &module.release_effects, &mut diagnostics);
    analyze_lifetimes_with_context(module, &callables)
}

fn analyze_lifetimes_with_context(
    module: &SemModule,
    callables: &CallableContext<'_>,
) -> BTreeMap<CallableId, CheckedFunction> {
    let mut functions = BTreeMap::new();
    for function in &module.functions {
        let (_, analysis) = check_function_with_context(
            &module.defs,
            function,
            Some(callables),
            &module.type_facts,
            &module.aggregate_shapes,
            &module.variant_shapes,
            &module.resources,
        );
        if let Some(analysis) = analysis {
            functions.insert(function.callable, analysis);
        }
    }
    functions
}

/// Report one opaque receiver refusal per authored close body.
pub(crate) fn close_body_refusals(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Vec<(CallableId, crate::SirSourceRefusal)> {
    module
        .functions
        .iter()
        .filter_map(|function| {
            checked
                .get(&function.callable)?
                .place_lifetimes()
                .unconsumed_close()?;
            let receiver = function.params.first()?;
            let span = function
                .bindings
                .first()
                .filter(|binding| !binding.span.is_empty())
                .map_or_else(|| function.span.clone(), |binding| binding.span.clone());
            Some((
                function.callable,
                crate::SirSourceRefusal {
                    help: Vec::new(),
                    kind: crate::SirOwnershipError::CloseReceiver,
                    message: format!(
                        "`{}` must consume its receiver on every path through its own `close`",
                        receiver.ty.user_facing()
                    ),
                    span: Some(span),
                    step: None,
                    source: function.source_origin.clone(),
                },
            ))
        })
        .collect()
}

/// Every published dispatch table names one exact implementation per slot,
/// and each implementation's signature is the slot's signature with the
/// concrete receiver restored. A table whose slot disagrees with its body
/// would produce a call through a mismatched ABI, so it fails closed here
/// rather than at emission.
fn verify_vtables(module: &SemModule, diagnostics: &mut Vec<SirDiagnostic>) {
    let mut erasures = HashSet::default();
    for (index, vtable) in module.vtables.iter().enumerate() {
        let expected =
            crate::SemVtableId(u32::try_from(index).expect("SIR vtable count exceeds u32"));
        let mut refuse = |reason: String| {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidVtable {
                vtable: vtable.id,
                reason,
            }));
        };
        if vtable.id != expected {
            refuse(format!(
                "non-canonical table position: expected {}, found {}",
                expected.0, vtable.id.0
            ));
        }
        if let Err(reason) = crate::model::require_dyn_trait_ids(&vtable.dyn_ty) {
            refuse(reason);
        }
        if vtable.shared != vtable.dyn_ty.is_shared_trait_object() {
            refuse("the table disagrees with the checked trait object's ownership".into());
        }
        if vtable.shared
            && module
                .type_facts
                .get(&vtable.concrete_ty)
                .is_none_or(|facts| facts.clone == hew_types::CloneKind::None)
        {
            refuse("a shared table requires a concrete clone recipe".into());
        }
        if !erasures.insert((vtable.dyn_ty.clone(), vtable.concrete_ty.clone())) {
            refuse("the same erasure is published twice".into());
        }
        let mut methods = HashSet::default();
        let mut previous = None;
        for slot in &vtable.slots {
            if !methods.insert(&slot.method) {
                refuse(format!(
                    "slot {} repeats trait method `{}`",
                    slot.slot,
                    module.defs.path(slot.method)
                ));
            }
            if previous.is_some_and(|previous| slot.slot <= previous) {
                refuse(format!(
                    "slot {} for `{}` is out of layout order",
                    slot.slot,
                    module.defs.path(slot.method)
                ));
                continue;
            }
            previous = Some(slot.slot);
            let Some(callee) = module.callable(slot.callee) else {
                refuse(format!(
                    "slot {} for `{}` names no callable",
                    slot.slot,
                    module.defs.path(slot.method)
                ));
                continue;
            };
            let Some((receiver, arguments)) = callee.signature.params.split_first() else {
                refuse(format!(
                    "slot {} implementation `{}` takes no receiver",
                    slot.slot, callee.symbol
                ));
                continue;
            };
            if callee.signature.failure_domain != slot.signature.failure_domain
                || receiver.ty != vtable.concrete_ty
                || arguments.iter().map(|param| &param.ty).ne(slot
                    .signature
                    .params
                    .iter()
                    .map(|param| &param.ty))
                || callee
                    .signature
                    .erased_return_ty(slot.receiver, &module.type_facts)
                    != Ok(&slot.signature.return_ty)
                || arguments
                    .iter()
                    .zip(&slot.signature.params)
                    .any(|(implementation, boundary)| {
                        !crate::model::dyn_passing_admits(boundary.passing, implementation.passing)
                    })
            {
                refuse(format!(
                    "slot {} implementation `{}` differs from the dispatch signature",
                    slot.slot, callee.symbol
                ));
            }
        }
    }
}

fn verify_resources(module: &SemModule, diagnostics: &mut Vec<SirDiagnostic>) {
    let bodies: BTreeSet<_> = module.functions.iter().map(|body| body.callable).collect();
    for (key, _) in module.type_facts.iter().filter(|(key, facts)| {
        crate::resource::builtin_resource_release(&key.0).is_some()
            || module.aggregate_shapes.iter().any(|shape| {
                shape.aggregate_ty == key.0
                    && shape.marker == hew_types::DeclarationMarker::Resource
            })
            || (matches!(
                key.0,
                ResolvedTy::Named {
                    head: hew_types::TypeHead::Nominal(_) | hew_types::TypeHead::Param(_),
                    is_opaque: true,
                    ..
                }
            ) && facts.class == hew_types::ValueClass::AffineResource)
    }) {
        if !module.resources.contains_key(&key.0) {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidResourceType {
                ty: key.0.clone(),
                reason: "resource type has no checked release contract".into(),
            }));
        }
    }
    for (ty, release) in &module.resources {
        let result = module
            .type_facts
            .get(ty)
            .ok_or_else(|| "resource release has no exact type facts".to_string())
            .and_then(|facts| {
                crate::resource::verify_resource_release(&module.defs, ty, release, *facts)
            })
            .and_then(|()| {
                let (declaration, close) = match release {
                    crate::ResourceRelease::RecordClose { lifecycle, close } => {
                        (lifecycle.close_declaration, *close)
                    }
                    crate::ResourceRelease::OpaqueClose { lifecycle, close } => {
                        (lifecycle.close_declaration, *close)
                    }
                    _ => return Ok(()),
                };
                let callable = module
                    .callables
                    .get(close.0 as usize)
                    .ok_or_else(|| "authored release names no admitted callable".to_string())?;
                if !bodies.contains(&close) {
                    return Err("authored release has no concrete close body".into());
                }
                if callable.declaration != declaration
                    || callable.signature.params.len() != 1
                    || callable.signature.params[0].ty != *ty
                    || callable.signature.params[0].passing != crate::SemParamPassing::Consume
                    || callable.signature.return_ty != ResolvedTy::Unit
                {
                    return Err(
                        "authored release callable must consume its exact owner and return unit"
                            .into(),
                    );
                }
                Ok(())
            });
        if let Err(reason) = result {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidResourceType {
                ty: ty.clone(),
                reason,
            }));
        }
    }
}

fn verify_release_contracts(
    module: &SemModule,
    diagnostics: &mut Vec<SirDiagnostic>,
) -> BTreeMap<ResolvedTy, crate::TypeReleaseEffects> {
    verify_resources(module, diagnostics);
    let expected = module.derive_release_effects();
    for (key, facts) in &module.type_facts {
        let effects = expected[&key.0];
        let reason = match module.release_effects.get(&key.0) {
            Some(row) if *row != effects => {
                "release effects disagree with the checked release recipe"
            }
            None if effects != crate::TypeReleaseEffects::default()
                || !matches!(
                    facts.class,
                    hew_types::ValueClass::BitCopy | hew_types::ValueClass::View
                ) =>
            {
                "managed type has no release effects row"
            }
            _ => continue,
        };
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidResourceType {
            ty: key.0.clone(),
            reason: reason.into(),
        }));
    }
    for ty in module
        .release_effects
        .keys()
        .filter(|ty| !expected.contains_key(*ty))
    {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidResourceType {
            ty: ty.clone(),
            reason: "release effects have no exact type facts".into(),
        }));
    }
    expected
}

/// Verify all module contracts and every body, retaining their checked places
/// and lifetime dispositions for the next compiler stage. Module context is
/// checked once; each body's place plan and lifetime flow are computed once.
///
/// # Errors
/// Returns all diagnostics from the same checks used by [`verify_module`].
pub fn check_module(module: &SemModule) -> Result<CheckedModule<'_>, Vec<SirDiagnostic>> {
    let BodyCertificates {
        functions,
        diagnostics,
    } = check_lowering(module);
    if diagnostics.is_empty() {
        Ok(CheckedModule {
            module,
            functions: Cow::Owned(functions),
        })
    } else {
        Err(diagnostics)
    }
}

/// Keep partial lifetime results even on failure so source refusals take
/// precedence over diagnostics about incomplete lowering.
fn check_lowering(module: &SemModule) -> BodyCertificates {
    let mut checks = BodyCertificates::default();
    let release_effects = verify_release_contracts(module, &mut checks.diagnostics);
    let callables = verify_callable_table(module, &release_effects, &mut checks.diagnostics);
    check_tables(module, &callables, &mut checks.diagnostics);
    check_bodies(
        module,
        &callables,
        &mut checks.diagnostics,
        &mut checks.functions,
    );
    checks
}

fn verify_clone_impls(
    module: &SemModule,
    callables: &CallableContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    for (ty, &id) in &module.clone_impls {
        let valid = callables.by_id.get(&id).is_some_and(|callee| {
            let signature = &callee.signature;
            callee.kind == SemCallableKind::HewDirect
                && signature.return_ty == *ty
                && matches!(signature.params.as_slice(), [receiver]
                    if receiver.ty == *ty && receiver.passing == SemParamPassing::Borrow)
        }) && module
            .type_facts
            .get(ty)
            .is_some_and(|row| row.clone == hew_types::CloneKind::DeepCopy);
        if !valid {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: id,
                reason: format!("invalid clone recipe for `{}`", ty.user_facing()),
            }));
        }
    }
}

fn check_tables(
    module: &SemModule,
    callables: &CallableContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    verify_aggregate_shapes(module, diagnostics);
    verify_variant_shapes(module, diagnostics);
    verify_vtables(module, diagnostics);

    for (key, render) in &module.structural_display {
        let result = verify_structural_rendering(module, key, render);
        if let Err(reason) = result {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidStructuralRendering {
                ty: key.value.clone(),
                reason,
            }));
        }
    }

    verify_clone_impls(module, callables, diagnostics);
    for ((ty, capability), plan) in &module.value_capabilities {
        if let Err(reason) =
            crate::capability::verify_value_capability(module, ty, *capability, plan)
        {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidValueCapability {
                ty: ty.clone(),
                capability: *capability,
                reason,
            }));
        }
    }
    for key in module.type_facts.keys() {
        if hew_types::runtime_call::collection_type_arguments(&key.0).is_some() {
            if let Err(reason) = crate::model::collection_value_dependencies(
                &key.0,
                &module.type_facts,
                &module.aggregate_shapes,
                &module.variant_shapes,
                &module.resources,
            ) {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidCollectionType {
                    ty: key.0.clone(),
                    reason,
                }));
            }
        }
    }
}

fn check_bodies(
    module: &SemModule,
    callables: &CallableContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
    functions: &mut BTreeMap<CallableId, CheckedFunction>,
) {
    let checks = crate::map_functions(module.functions.iter(), |function| {
        let mut required = Vec::new();
        verify_required_value_capabilities(module, function, &mut required);
        let mut body = Vec::new();
        verify_constant_references(module, function, &mut body);
        let (function_diagnostics, analysis) = check_function_with_context(
            &module.defs,
            function,
            Some(callables),
            &module.type_facts,
            &module.aggregate_shapes,
            &module.variant_shapes,
            &module.resources,
        );
        body.extend(at_user_source(module, function, function_diagnostics));
        (required, body, analysis)
    });
    // Duplicate declarations depend on preceding bodies. Keep their diagnostics
    // between the capability and body checks for each function.
    let mut names = HashSet::default();
    let mut declarations = HashSet::default();
    for (function, (required, body, analysis)) in module.functions.iter().zip(checks) {
        diagnostics.extend(required);
        if !names.insert(&function.name) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::DuplicateFunctionName(function.name.clone()),
            ));
        }
        let monomorphic_body = callables
            .callable(function.callable)
            .is_none_or(|callable| matches!(callable.instance, CallableInstance::Monomorphic));
        if monomorphic_body && !declarations.insert(function.declaration) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::DuplicateFunctionDeclaration(format!(
                    "{:?}",
                    function.declaration
                )),
            ));
        }
        diagnostics.extend(body);
        if let Some(analysis) = analysis {
            functions.insert(function.callable, analysis);
        }
    }
    for function in &module.functions {
        check_deferred_calls(module, function, functions, diagnostics);
    }
}

/// Constant references name module-owned literals or selected actor protocols.
fn verify_constant_references(
    module: &SemModule,
    function: &SemFunction,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
        if let SemOpKind::ActorIngressAdapter(adapter) = operation.kind {
            if let Err(reason) = adapter.handler(&module.actors) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidOperation {
                        op: operation.id,
                        reason,
                    },
                ));
            }
        }
        let missing = match operation.kind {
            SemOpKind::ConstStr(id) => !module.string_literals.contains_key(&id),
            SemOpKind::ConstBytes(id) => !module.bytes_literals.contains_key(&id),
            _ => false,
        };
        if missing {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidOperation {
                    op: operation.id,
                    reason: "literal operation references a missing module pool entry".to_string(),
                },
            ));
        }
    }
}

fn verify_structural_rendering(
    module: &SemModule,
    key: &crate::StructuralType,
    render: &crate::SemStructuralRender,
) -> Result<(), String> {
    if let Some(id) = render.display {
        let callable = module
            .callable(id)
            .ok_or("structural Display names an absent callable")?;
        if !render.members.is_empty()
            || callable.signature.params.len() != 1
            || callable.signature.params[0].ty != key.value
            || !matches!(
                callable.signature.params[0].passing,
                SemParamPassing::Borrow | SemParamPassing::ReadOnly
            )
            || callable.signature.return_ty != ResolvedTy::String
        {
            return Err(
                "structural Display has an incompatible borrowed formatter signature".into(),
            );
        }
        return Ok(());
    }
    let expected: Vec<ResolvedTy> = match &key.value {
        ResolvedTy::Tuple(fields) => fields.clone(),
        ResolvedTy::Array(element, _) => vec![(**element).clone()],
        ResolvedTy::Named {
            is_opaque: true, ..
        } => Vec::new(),
        ResolvedTy::Named {
            head:
                hew_types::TypeHead::Builtin(
                    hew_types::BuiltinType::Vec | hew_types::BuiltinType::HashMap,
                ),
            args,
            ..
        } => args.clone(),
        ty => module
            .aggregate_shape_for_type(ty)
            .map(|shape| shape.fields.iter().map(|field| field.ty.clone()).collect())
            .or_else(|| {
                module.variant_shape_for_type(ty).map(|shape| {
                    shape
                        .variants
                        .iter()
                        .flat_map(|variant| {
                            variant
                                .visible_fields()
                                .iter()
                                .map(|field| field.ty.clone())
                        })
                        .collect()
                })
            })
            .unwrap_or_default(),
    };
    if expected
        .iter()
        .ne(render.members.iter().map(|member| &member.value))
    {
        return Err(
            "structural rendering children disagree with the value's semantic fields".into(),
        );
    }
    if render
        .members
        .iter()
        .any(|member| !module.structural_display.contains_key(member))
    {
        return Err("structural rendering has an unselected child".into());
    }
    Ok(())
}

fn verify_required_value_capabilities(
    module: &SemModule,
    function: &SemFunction,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    use hew_types::runtime_call::{MapValueOp, SetValueOp};
    use hew_types::{RuntimeCallFamily, ValueCapability};

    let types = std::cell::OnceCell::new();
    for block in &function.blocks {
        let mut required = Vec::new();
        if let SemTerminator::RtCall { family, args, .. } = &block.terminator {
            if let Some((_, [element, ..])) = args
                .first()
                .filter(|_| !family.value_callback_capabilities().is_empty())
                .and_then(|argument| {
                    types
                        .get_or_init(|| function.value_types())
                        .get(&argument.operand.value)
                        .copied()
                })
                .and_then(hew_types::runtime_call::collection_type_arguments)
            {
                required.extend(
                    family
                        .value_callback_capabilities()
                        .iter()
                        .map(|capability| (element.clone(), *capability)),
                );
            }
        }
        if let SemTerminator::WireCodec { codec, plan, .. } = &block.terminator {
            if !codec.is_serialize() {
                plan.visit_decode_capabilities(&mut |ty, capability| {
                    required.push((ty.clone(), capability));
                });
            }
        }
        if let SemTerminator::RtCall {
            family:
                RuntimeCallFamily::Map(MapValueOp::New) | RuntimeCallFamily::Set(SetValueOp::New),
            result: crate::CallResult::Value(result),
            ..
        } = &block.terminator
        {
            if let Some((_, [key, ..])) =
                hew_types::runtime_call::collection_type_arguments(&result.ty)
            {
                required.extend(
                    [ValueCapability::Hash, ValueCapability::Eq]
                        .map(|capability| (key.clone(), capability)),
                );
            }
        }
        for (ty, capability) in required {
            if !module
                .value_capabilities
                .contains_key(&(ty.clone(), capability))
            {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidValueCapability {
                        ty,
                        capability,
                        reason: "collection callback requires its selected value method".into(),
                    },
                ));
            }
        }
        if let SemTerminator::ValueCall { ty, capability, .. } = &block.terminator {
            let checked = module
                .value_capabilities
                .get(&(ty.clone(), *capability))
                .ok_or_else(|| "value call requires its exact selected method".to_string())
                .and_then(|plan| {
                    crate::capability::verify_value_capability(module, ty, *capability, plan)
                });
            if let Err(reason) = checked {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidValueCapability {
                        ty: ty.clone(),
                        capability: *capability,
                        reason,
                    },
                ));
            }
        }
    }
}

fn check_deferred_calls(
    module: &SemModule,
    function: &SemFunction,
    checked: &BTreeMap<CallableId, CheckedFunction>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    diagnostics.extend(
        crate::defer::suspensions(module, function, checked)
            .into_iter()
            .map(|suspension| {
                diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: suspension.reason.into(),
                    },
                )
            }),
    );
}

/// Verify one function against the callable and release contracts in `module`.
///
/// Use this at an inter-IR boundary that can receive direct calls.  The
/// context-free [`verify_function`] remains useful for local CFG construction,
/// but cannot prove a `CallableId`'s signature or ABI facts in isolation.
#[must_use]
pub fn verify_function_in_module(module: &SemModule, function: &SemFunction) -> Vec<SirDiagnostic> {
    place_lifetimes(module, function).err().unwrap_or_default()
}

/// Check one function and return cleanup dispositions from its lifetime flow.
/// No producer flag or physical fault-carrier inference may replace this query.
/// This query validates the module's release recipes and effects before
/// analyzing the body. Compiler stage boundaries should use [`check_module`]
/// to retain the checked place plan and lifetime result alongside module facts.
///
/// # Errors
/// Returns the same semantic diagnostics as function verification, including
/// invalid callable contracts, storage activity, loans and linear cleanup.
///
/// # Panics
/// Panics only if an internal verifier inconsistency accepts a function without
/// producing its checked lifetime result.
pub fn place_lifetimes(
    module: &SemModule,
    function: &SemFunction,
) -> Result<crate::PlaceLifetimes, Vec<SirDiagnostic>> {
    let mut diagnostics = Vec::new();
    let release_effects = verify_release_contracts(module, &mut diagnostics);
    if !diagnostics.is_empty() {
        return Err(diagnostics);
    }
    let callables = verify_callable_table(module, &release_effects, &mut diagnostics);
    verify_required_value_capabilities(module, function, &mut diagnostics);
    if crate::defer::has_actions(function) {
        check_deferred_calls(
            module,
            function,
            &analyze_lifetimes_with_context(module, &callables),
            &mut diagnostics,
        );
    }
    let (function_diagnostics, lifetimes) = check_function_with_context(
        &module.defs,
        function,
        Some(&callables),
        &module.type_facts,
        &module.aggregate_shapes,
        &module.variant_shapes,
        &module.resources,
    );
    diagnostics.extend(function_diagnostics);
    if diagnostics.is_empty() {
        Ok(lifetimes
            .expect("valid function has checked place lifetimes")
            .lifetimes)
    } else {
        Err(diagnostics)
    }
}

/// Verify one semantic SSA function before it crosses into another SIR pass
/// or the ownership/layout MIR boundary.
///
/// Public so every consumer can fail closed without relying on whole-module
/// verification having run first. Without a
/// module it carries neither the callable table nor the §6.2 fact table, so it
/// refuses a parameter, whose §1.2 kind is its ABI slot, and a value whose type
/// §1.1 cannot class without declaration facts. Use
/// [`verify_function_in_module`] wherever those facts exist.
#[allow(
    clippy::too_many_lines,
    reason = "the verifier keeps SSA collection, CFG shape, and dominance checks together so the stage boundary is auditable"
)]
#[must_use]
pub fn verify_function(function: &SemFunction) -> Vec<SirDiagnostic> {
    verify_function_with_facts(function, &TypeFactTable::new())
}

/// Verify one function against the §6.2 fact table its module carries.
///
/// A function verified away from its module has no fact table to read, so a
/// value whose class needs declaration facts is refused rather than admitted.
/// A pass that holds the module passes its table here so the kind it audits is
/// the one the lowering wrote.
#[must_use]
pub(crate) fn verify_function_with_facts(
    function: &SemFunction,
    facts: &TypeFactTable,
) -> Vec<SirDiagnostic> {
    verify_function_with_context(
        &hew_types::DefTable::new(),
        function,
        None,
        facts,
        &[],
        &[],
        &BTreeMap::new(),
    )
}

/// Verify the semantic precondition for discarding blocks during a CFG rewrite.
///
/// `rewritten` is the post-edge-rewrite, pre-compaction candidate, so both
/// functions still use the same block identities. Only blocks reachable in
/// `original` and newly unreachable in `rewritten` are examined. The rewrite
/// fails closed if such a block contains a potentially trapping operation, a
/// value outside the proven no-drop domain, or an ownership transfer/discharge.
#[must_use]
pub(crate) fn verify_cfg_discard_safety(
    original: &SemFunction,
    original_cfg: &crate::CfgIndex,
    rewritten_cfg: &crate::CfgIndex,
) -> Vec<SirDiagnostic> {
    let discarded = original_cfg
        .reachable()
        .difference(rewritten_cfg.reachable())
        .copied()
        .collect::<BTreeSet<_>>();
    let mut diagnostics = Vec::new();

    for block in &original.blocks {
        if !discarded.contains(&block.id) {
            continue;
        }
        for argument in &block.args {
            if !is_initial_value_type(&argument.ty) {
                diagnostics.push(cfg_discard_diag(
                    original,
                    block.id,
                    CfgDiscardSafetyReason::DropObligationValue {
                        value: argument.value,
                    },
                ));
            }
        }
        for operation in &block.ops {
            if operation.kind.effects().may_trap()
                || matches!(operation.kind, SemOpKind::RegisterDefer { .. })
            {
                diagnostics.push(cfg_discard_diag(
                    original,
                    block.id,
                    CfgDiscardSafetyReason::MayTrap { op: operation.id },
                ));
            }
            for result in &operation.results {
                if !is_initial_value_type(&result.ty) {
                    diagnostics.push(cfg_discard_diag(
                        original,
                        block.id,
                        CfgDiscardSafetyReason::DropObligationValue { value: result.id },
                    ));
                }
            }
            // An operand carries no mode: what a use does to its value is
            // the op it feeds, so the obligation question is asked of the
            // operation kind. A terminator in the admitted domain transfers no
            // obligation of its own - a `Suspend`'s `Move` inputs do, and they
            // arrive with the phase that emits one.
            if operation.kind.transfers_obligation() {
                operation.kind.visit_operands(|operand, use_| {
                    diagnostics.push(cfg_discard_diag(
                        original,
                        block.id,
                        CfgDiscardSafetyReason::DropObligationUse {
                            site: UseSite::Operation {
                                op: operation.id,
                                operand,
                                value: use_.value,
                            },
                        },
                    ));
                });
            }
        }
        if matches!(
            block.terminator,
            SemTerminator::EnterDefer { .. }
                | SemTerminator::FinishDefer { .. }
                | SemTerminator::CleanupDispatch { .. }
                | SemTerminator::RecoverFault { .. }
                | SemTerminator::CheckedRaiseFault { .. }
                | SemTerminator::CheckedBinary { .. }
                | SemTerminator::Materialize { .. }
                | SemTerminator::SwitchVariant { .. }
                | SemTerminator::Trap { .. }
                | SemTerminator::Panic { .. }
        ) {
            diagnostics.push(cfg_discard_diag(
                original,
                block.id,
                CfgDiscardSafetyReason::MayTrapTerminator,
            ));
        }
    }

    diagnostics
}

fn cfg_discard_diag(
    function: &SemFunction,
    block: BlockId,
    reason: CfgDiscardSafetyReason,
) -> SirDiagnostic {
    diag(
        function,
        SirDiagnosticKind::UnsafeCfgDiscard { block, reason },
    )
}

pub(crate) fn verify_function_with_context(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    callable_context: Option<&CallableContext<'_>>,
    facts: &TypeFactTable,
    aggregate_shapes: &[SemAggregateShape],
    variant_shapes: &[SemVariantShape],
    resources: &BTreeMap<ResolvedTy, crate::ResourceRelease>,
) -> Vec<SirDiagnostic> {
    check_function_with_context(
        defs,
        function,
        callable_context,
        facts,
        aggregate_shapes,
        variant_shapes,
        resources,
    )
    .0
}

/// What verifying a rewritten body needs from the rest of its module.
pub(crate) struct BodyChecks<'a> {
    pub(crate) defs: &'a hew_types::DefTable,
    pub(crate) facts: &'a TypeFactTable,
    pub(crate) aggregates: &'a [SemAggregateShape],
    pub(crate) variants: &'a [SemVariantShape],
    pub(crate) resources: &'a BTreeMap<ResolvedTy, crate::ResourceRelease>,
    pub(crate) clone_impls: &'a BTreeMap<ResolvedTy, CallableId>,
    context: CallableContext<'a>,
}

impl<'a> BodyChecks<'a> {
    /// Separate the bodies a pass rewrites from the facts that judge them.
    pub(crate) fn split(module: &'a mut SemModule) -> (Self, &'a mut [SemFunction]) {
        let context = callable_context(
            &module.defs,
            &module.callables,
            &module.closures,
            &module.callable_specializations,
            &module.actors,
            &module.supervisors,
            &module.vtables,
            &module.offloads,
            &module.release_effects,
        );
        let checks = Self {
            defs: &module.defs,
            facts: &module.type_facts,
            aggregates: &module.aggregate_shapes,
            variants: &module.variant_shapes,
            resources: &module.resources,
            clone_impls: &module.clone_impls,
            context,
        };
        (checks, &mut module.functions)
    }

    /// Which types a program cannot observe being copied or released.
    pub(crate) fn silent_types(&self) -> crate::element_loans::SilentTypes<'a> {
        crate::element_loans::SilentTypes::new(
            self.facts,
            self.aggregates,
            self.variants,
            self.clone_impls,
        )
    }

    /// Retain the certificate that admitted a proposal. A later rewrite
    /// must replace it or leave the body for final verification.
    pub(crate) fn check(
        &self,
        function: &SemFunction,
    ) -> Result<CheckedFunction, Vec<SirDiagnostic>> {
        let (diagnostics, checked) = check_function_with_context(
            self.defs,
            function,
            Some(&self.context),
            self.facts,
            self.aggregates,
            self.variants,
            self.resources,
        );
        if diagnostics.is_empty() {
            Ok(checked.expect("valid body has a lifetime analysis"))
        } else {
            Err(diagnostics)
        }
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "the verifier keeps SSA collection, CFG shape, and dominance checks together so the stage boundary is auditable"
)]
fn check_function_with_context(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    callable_context: Option<&CallableContext<'_>>,
    facts: &TypeFactTable,
    aggregate_shapes: &[SemAggregateShape],
    variant_shapes: &[SemVariantShape],
    resources: &BTreeMap<ResolvedTy, crate::ResourceRelease>,
) -> (Vec<SirDiagnostic>, Option<CheckedFunction>) {
    let mut diagnostics = Vec::new();
    let defers = crate::defer::plan(function);
    if let Err(reason) = defers
        .as_ref()
        .map_err(ToString::to_string)
        .and_then(|_| crate::task_scope::verify(function))
    {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator { reason },
        ));
    }
    verify_function_callable_identity(function, callable_context, &mut diagnostics);
    let callable = callable_context.and_then(|context| context.callable(function.callable));
    let actor = callable.and_then(|callee| match callee.kind {
        SemCallableKind::HewActor(id) => callable_context
            .and_then(|context| context.actors.get(id.0 as usize))
            .filter(|actor| actor.bodies().any(|body| body == function.callable)),
        _ => None,
    });
    if let Err(reason) = verify_capture_places(function, callable_context)
        .and_then(|()| crate::actor::verify_places(function, actor, callable.map(|c| &c.instance)))
    {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidCallable {
                callable: function.callable,
                reason,
            },
        ));
    }
    let mut blocks = BTreeMap::new();
    for (index, block) in function.blocks.iter().enumerate() {
        let expected = BlockId(
            u32::try_from(index).expect("SIR block count exceeds the module-local ID range"),
        );
        if block.id != expected {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::NonCanonicalBlockOrder {
                    expected,
                    actual: block.id,
                },
            ));
        }
        if blocks.insert(block.id, block).is_some() {
            diagnostics.push(diag(function, SirDiagnosticKind::DuplicateBlock(block.id)));
        }
    }
    if !blocks.contains_key(&function.entry) {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::MissingEntry(function.entry),
        ));
    } else if let Some(entry) = blocks.get(&function.entry) {
        if !entry.args.is_empty() {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::EntryBlockArgs {
                    entry: function.entry,
                    actual: entry.args.len(),
                },
            ));
        }
    }
    let mut values = HashSet::default();
    let mut types = HashMap::default();
    let mut definitions = HashMap::default();
    let mut operations = HashSet::default();
    for (index, param) in function.params.iter().enumerate() {
        record_value(function, param.value, &mut values, &mut diagnostics);
        // §1.2 rule 3: a parameter's kind is its header slot before it is its
        // type's class, so the audit reads the slot the lowering read. Without
        // the callable table there is no slot to read, and the rule has no
        // authority to audit against: that is a finding, not a `ReadOnly`
        // default, which would admit a `Guaranteed` borrow slot as `Owned` and
        // refuse the borrow slot the lowering actually wrote.
        let expected = match callable_context
            .and_then(|context| context.param_passing(function.callable, index))
        {
            Some(passing) => crate::OwnKind::of_param(&param.ty, passing, facts),
            None => Err(format!(
                "parameter {index} has no header slot in the callable table, so §1.2 rule 3 has no ABI fact to audit its ownership kind against"
            )),
        };
        verify_own_kind(
            function,
            param.value,
            &param.ty,
            param.own,
            expected,
            &mut diagnostics,
        );
        types.insert(param.value, param.ty.clone());
        definitions.insert(param.value, (function.entry, DefinitionPoint::BlockEntry));
    }
    // Values the lowering declared as loans. Each one's own kind is audited
    // against its own producer; this index only says which *consumers* inherit
    // a loan rather than an owner.
    let loaned_values: HashSet<ValueId> = function
        .params
        .iter()
        .filter(|param| param.own == crate::OwnKind::Guaranteed)
        .map(|param| param.value)
        .chain(function.blocks.iter().flat_map(|block| {
            block
                .args
                .iter()
                .filter(|arg| arg.own == crate::OwnKind::Guaranteed)
                .map(|arg| arg.value)
                .chain(block.ops.iter().flat_map(|op| {
                    op.results
                        .iter()
                        .filter(|result| result.own == crate::OwnKind::Guaranteed)
                        .map(|result| result.id)
                }))
        }))
        .collect();
    // Blocks that receive a loan through their block arguments: the normal
    // successor of a runtime call whose contract result is `Borrowed`, and the
    // arms of a switch over a loaned scrutinee. A loan's kind comes from the
    // borrow, not from its type's class.
    let borrow_continuations: HashSet<BlockId> = function
        .blocks
        .iter()
        .flat_map(|block| match &block.terminator {
            crate::SemTerminator::RtCall { family, normal, .. }
                if matches!(
                    family.semantic_contract().map(|contract| contract.result),
                    Some(hew_types::RuntimeResultEffect::Borrowed(_))
                ) =>
            {
                vec![normal.target]
            }
            crate::SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } if loaned_values.contains(&scrutinee.value) => {
                arms.iter().map(|arm| arm.target.target).collect()
            }
            _ => Vec::new(),
        })
        .collect();
    for block in &function.blocks {
        let borrowed_argument = borrow_continuations.contains(&block.id);
        for arg in &block.args {
            record_value(function, arg.value, &mut values, &mut diagnostics);
            verify_own_kind(
                function,
                arg.value,
                &arg.ty,
                arg.own,
                if borrowed_argument {
                    crate::OwnKind::of_loan_result(&arg.ty, facts)
                } else {
                    crate::OwnKind::of_ty(&arg.ty, facts)
                },
                &mut diagnostics,
            );
            types.insert(arg.value, arg.ty.clone());
            definitions.insert(arg.value, (block.id, DefinitionPoint::BlockEntry));
        }
        for (op_index, op) in block.ops.iter().enumerate() {
            if !operations.insert(op.id) {
                diagnostics.push(diag(function, SirDiagnosticKind::DuplicateOp(op.id)));
            }
            for result in &op.results {
                record_value(function, result.id, &mut values, &mut diagnostics);
                verify_own_kind(
                    function,
                    result.id,
                    &result.ty,
                    result.own,
                    crate::OwnKind::of_ty(&result.ty, facts).map(|own| {
                        if op.kind.borrow_parent().is_some() {
                            crate::OwnKind::Guaranteed
                        } else {
                            own
                        }
                    }),
                    &mut diagnostics,
                );
                types.insert(result.id, result.ty.clone());
                definitions.insert(result.id, (block.id, DefinitionPoint::Operation(op_index)));
            }
        }
        if let SemTerminator::Call { id, .. }
        | SemTerminator::WireCodec { id, .. }
        | SemTerminator::RtCall { id, .. }
        | SemTerminator::ExternCall { id, .. }
        | SemTerminator::ActorCall { id, .. }
        | SemTerminator::ValueCall { id, .. }
        | SemTerminator::IndirectCall { id, .. }
        | SemTerminator::DynCall { id, .. }
        | SemTerminator::CheckedBinary { id, .. }
        | SemTerminator::SwitchVariant { id, .. } = &block.terminator
        {
            if !operations.insert(*id) {
                diagnostics.push(diag(function, SirDiagnosticKind::DuplicateOp(*id)));
            }
        }
        if let Some(operation) = block.terminator.materialization() {
            if !operations.insert(operation.id) {
                diagnostics.push(diag(function, SirDiagnosticKind::DuplicateOp(operation.id)));
            }
        }
        // A runtime family whose contract result is a loan defines a
        // `Guaranteed` value: the receiver keeps the obligation.
        let borrowed_result = matches!(
            &block.terminator,
            crate::SemTerminator::RtCall { family, .. }
                if matches!(
                    family.semantic_contract().map(|contract| contract.result),
                    Some(hew_types::RuntimeResultEffect::Borrowed(_))
                )
        ) || matches!(
            &block.terminator,
            crate::SemTerminator::SwitchVariant { scrutinee, .. }
                if loaned_values.contains(&scrutinee.value)
        );
        block.terminator.visit_results(|result| {
            record_value(function, result.id, &mut values, &mut diagnostics);
            verify_own_kind(
                function,
                result.id,
                &result.ty,
                result.own,
                if borrowed_result {
                    crate::OwnKind::of_loan_result(&result.ty, facts)
                } else {
                    crate::OwnKind::of_ty(&result.ty, facts)
                },
                &mut diagnostics,
            );
            types.insert(result.id, result.ty.clone());
            definitions.insert(result.id, (block.id, DefinitionPoint::NormalEdge));
        });
    }
    // §1.6's binding table is read by every user-facing wall, so a row naming
    // a target this body never defines is refused rather than silently dropped
    // when the wall goes looking for the user's name.
    for binding in &function.bindings {
        let known = match binding.target {
            BindingTarget::Value(value) => values.contains(&value),
            BindingTarget::Place(place) => function.places.iter().any(|decl| decl.id == place),
        };
        if !known {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::UnknownBinding {
                    name: binding.name.clone(),
                    target: binding.target,
                },
            ));
        }
    }
    let projections =
        crate::projection::place_plan_for_body(defs, function, aggregate_shapes, facts, resources);
    if let Err(reason) = &projections {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidCallable {
                callable: function.callable,
                reason: reason.clone(),
            },
        ));
    }
    // Every value type is known before checking operations, edges, and
    // terminators. In particular this catches a malformed use whose value is
    // defined in a later block rather than silently skipping its type check.
    let variants = VariantVerifyContext {
        defs,
        facts,
        aggregate_shapes,
        shapes: variant_shapes,
    };
    // One cleanup-suffix fixed point serves every terminator in the body. It
    // is a whole-function fact, so recomputing it per terminator costs the
    // square of the block count on a body with many fallible calls.
    let cfg = crate::build_cfg_index(function);
    let cleanup = crate::lifetime::Cleanup::new(function, defers);
    let mut failure_paths = FailurePaths::new(&blocks);
    for block in &function.blocks {
        for op in block.ops.iter().chain(block.terminator.materialization()) {
            verify_callable_operation(
                function,
                op,
                &types,
                facts,
                callable_context,
                &mut diagnostics,
            );
            if let Some(result) = crate::projection::verify_operation(function, op, &types, facts)
                .or_else(|| crate::actor::verify_operation(function, op, &types, facts, actor))
                .or_else(|| verify_capture_operation(function, op, &types, facts, callable_context))
            {
                if let Err(reason) = result {
                    invalid_operation(function, op.id, reason, &mut diagnostics);
                }
                continue;
            }
            verify_operation_shape(
                function,
                op,
                &types,
                facts,
                aggregate_shapes,
                variant_shapes,
                &mut diagnostics,
            );
        }
        block.terminator.visit_successors(|edge| {
            let Some(target) = blocks.get(&edge.target) else {
                diagnostics.push(diag(function, SirDiagnosticKind::UnknownBlock(edge.target)));
                return;
            };
            if target.args.len() != edge.args.len() {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::EdgeArity {
                        from: block.id,
                        to: edge.target,
                        expected: target.args.len(),
                        actual: edge.args.len(),
                    },
                ));
            }
            for (argument, (value, target_arg)) in edge.args.iter().zip(&target.args).enumerate() {
                let Some(actual) = types.get(&value.value) else {
                    continue;
                };
                if actual != &target_arg.ty {
                    diagnostics.push(diag(
                        function,
                        SirDiagnosticKind::EdgeType {
                            from: block.id,
                            to: edge.target,
                            argument,
                            expected: target_arg.ty.user_facing().to_string(),
                            actual: actual.user_facing().to_string(),
                        },
                    ));
                }
            }
        });
        if let SemTerminator::Safepoint { cancel, .. } = &block.terminator {
            let mandatory_close = resources
                .values()
                .any(|release| release.close_callable() == Some(function.callable));
            // An authored close is never cancelled; only its entry keeps the
            // edge on which an exhausted stack fails the call.
            if cancel.is_none() != (mandatory_close && block.id != function.entry) {
                diagnostics.push(diag(function, SirDiagnosticKind::InvalidTerminator {
                    reason: "safepoint cancellation ancestry must match its authored close lifecycle".into(),
                }));
            }
        }
        verify_terminator_shape(
            function,
            block,
            &types,
            &mut failure_paths,
            &cfg,
            callable_context,
            &variants,
            &cleanup.suffixes,
            &mut diagnostics,
        );
    }
    if blocks.contains_key(&function.entry) {
        let dominators = crate::compute_indexed_dominators(&cfg);
        for block in &function.blocks {
            for (op_index, op) in block.ops.iter().enumerate() {
                verify_uses(
                    function,
                    &dominators,
                    &definitions,
                    block.id,
                    Some(op_index),
                    uses_in_op(function, op),
                    &mut diagnostics,
                );
            }
            verify_uses(
                function,
                &dominators,
                &definitions,
                block.id,
                None,
                uses_in_terminator(&block.terminator),
                &mut diagnostics,
            );
        }
    }
    if diagnostics.is_empty() {
        if let Err(reason) = slots::verify(defs, function, &cfg) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator { reason },
            ));
        }
    }
    let mut lifetimes = None;
    if let Ok(projections) = projections {
        let analysis = crate::lifetime::verify(
            function,
            actor,
            &projections,
            facts,
            aggregate_shapes,
            cleanup,
            resources,
            &|ty, disposition| {
                callable_context
                    .and_then(|context| context.release_effects.get(ty))
                    .is_some_and(|effects| match disposition {
                        crate::ReleaseDisposition::Whole => effects.whole.may_fault,
                        crate::ReleaseDisposition::Members => effects.members.may_fault,
                        crate::ReleaseDisposition::MustConsume => false,
                    })
            },
        );
        if let Some(operation) = analysis.lifetimes.unconsumed_close() {
            invalid_operation(
                function,
                operation,
                "opaque close cleanup still holds its own receiver".into(),
                &mut diagnostics,
            );
        }
        diagnostics.extend(analysis.violations.into_iter().map(|violation| {
            if let crate::lifetime::Obligation::LinearField { shape, field } = violation.obligation
            {
                let shape = &aggregate_shapes[shape.0 as usize];
                return diag(
                    function,
                    SirDiagnosticKind::UnconsumedLinearField {
                        owner: shape.aggregate_ty.user_facing().to_string(),
                        field: shape.fields[field as usize].name.clone(),
                        method: defs.name(function.declaration).to_string(),
                        span: function.span.clone(),
                        source_origin: function.source_origin.clone(),
                    },
                );
            }
            if violation.obligation != crate::lifetime::Obligation::None {
                let binding = violation
                    .value
                    .and_then(|value| function.binding_naming(value))
                    .or_else(|| {
                        violation.place.and_then(|place| {
                            let root = projections
                                .projection(place)
                                .map(|projection| projection.root);
                            match root {
                                Some(crate::OwnerRoot::Value(value)) => {
                                    function.binding_naming(value)
                                }
                                Some(
                                    crate::OwnerRoot::Local(root) | crate::OwnerRoot::Session(root),
                                ) => function.binding_rooting(root),
                                None => function.binding_rooting(place),
                            }
                        })
                    });
                let name = binding.map(|binding| binding.name.clone());
                let span =
                    binding.map_or_else(|| function.span.clone(), |binding| binding.span.clone());
                let source_origin = function.source_origin.clone();
                if violation.obligation == crate::lifetime::Obligation::ActionMovesReceiver {
                    return diag(
                        function,
                        SirDiagnosticKind::AbandonMovesSelf {
                            method: defs.name(function.declaration).to_string(),
                            span: function.span.clone(),
                            source_origin,
                        },
                    );
                }
                return diag(
                    function,
                    if violation.obligation == crate::lifetime::Obligation::Linear {
                        SirDiagnosticKind::UnconsumedLinear {
                            temporary: violation.value.filter(|_| name.is_none()),
                            binding: name,
                            within: generic_instance_name(defs, function, callable),
                            span,
                            source_origin,
                        }
                    } else {
                        SirDiagnosticKind::ReceiverAmbiguous {
                            binding: name,
                            span,
                            source_origin,
                        }
                    },
                );
            }
            diag(
                function,
                match (violation.value, violation.place) {
                    (_, Some(place)) => SirDiagnosticKind::PlaceLifetime {
                        block: violation.block,
                        place,
                        reason: violation.reason,
                    },
                    (Some(value), None) => SirDiagnosticKind::OwnershipLifetime {
                        block: violation.block,
                        value,
                        reason: violation.reason,
                    },
                    (None, None) => SirDiagnosticKind::FaultLifetime {
                        block: violation.block,
                        reason: violation.reason,
                    },
                },
            )
        }));
        lifetimes = Some(CheckedFunction {
            cfg,
            places: projections,
            lifetimes: analysis.lifetimes,
        });
    }
    (diagnostics, lifetimes)
}

#[allow(
    clippy::too_many_lines,
    reason = "callable identity, signature, and root-entry invariants share one auditable module boundary"
)]
fn verify_callable_table<'a>(
    module: &'a SemModule,
    release_effects: &'a BTreeMap<ResolvedTy, crate::TypeReleaseEffects>,
    diagnostics: &mut Vec<SirDiagnostic>,
) -> CallableContext<'a> {
    let mut actor_declarations = HashSet::default();
    for actor in &module.actors {
        let checked = actor.validate(module).and_then(|()| {
            if actor_declarations.insert((
                &actor.declaration,
                &actor.handle_ty,
                &actor.lambda_args,
                &actor.interceptor_chain,
            )) {
                Ok(())
            } else {
                Err("actor instance is repeated".into())
            }
        });
        if let Err(reason) = checked {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidTerminator { reason }));
        }
    }
    let mut supervisor_declarations = HashSet::default();
    for supervisor in &module.supervisors {
        let checked = supervisor.validate(module).and_then(|()| {
            if supervisor_declarations.insert((
                &supervisor.declaration,
                &supervisor.handle_ty,
                &supervisor.interceptor_chain,
            )) {
                Ok(())
            } else {
                Err("supervisor instance is repeated".into())
            }
        });
        if let Err(reason) = checked {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidTerminator { reason }));
        }
    }
    let mut instances = HashSet::default();
    for closure in &module.closures {
        let result = closure.validate(module).and_then(|()| {
            if instances.insert(closure.instance) {
                Ok(())
            } else {
                Err("closure literal is repeated within its enclosing instance".to_string())
            }
        });
        if let Err(reason) = result {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: closure
                    .entries
                    .first()
                    .map_or(closure.instance.enclosing, |entry| entry.body),
                reason,
            }));
        }
    }
    let generic_templates = verify_generic_template_headers(module, diagnostics);
    let mut by_id = BTreeMap::new();
    let mut ids = HashSet::default();
    let mut monomorphic_declarations = HashSet::default();
    let mut generic_declarations = HashSet::default();
    let mut generic_instances = HashSet::default();
    let mut actor_members = HashSet::default();
    let mut actor_interceptor_layers = HashSet::default();
    let mut symbols = HashSet::default();
    for (index, callable) in module.callables.iter().enumerate() {
        if callable.signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: "Hew bodies require the explicit recoverable fault ABI".into(),
            }));
        }
        let expected = CallableId(
            u32::try_from(index).expect("SIR callable count exceeds the module-local ID range"),
        );
        if callable.id != expected {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: format!(
                    "table position {index} requires id {:?}, found {:?}",
                    expected, callable.id
                ),
            }));
        }
        if !ids.insert(callable.id) {
            diagnostics.push(module_diag(SirDiagnosticKind::DuplicateCallableId(
                callable.id,
            )));
        }
        match &callable.instance {
            CallableInstance::Closure(id) => {
                if module.closure(*id).is_none_or(|closure| {
                    !closure
                        .entries
                        .iter()
                        .any(|entry| entry.body == callable.id)
                }) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "closure body has no matching canonical environment descriptor"
                            .to_string(),
                    }));
                }
            }
            CallableInstance::DirectBody { entry } => {
                if module.callable(*entry).is_none_or(|declared| {
                    declared.declaration != callable.declaration
                        || !matches!(
                            declared.instance,
                            CallableInstance::Monomorphic | CallableInstance::Generic(_)
                        )
                        || !admits_direct_signature(
                            module,
                            &declared.signature,
                            &callable.signature,
                        )
                }) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "direct body differs from its declared entry".into(),
                    }));
                }
            }
            CallableInstance::Monomorphic => {
                if !monomorphic_declarations.insert(callable.declaration) {
                    diagnostics.push(module_diag(
                        SirDiagnosticKind::DuplicateCallableDeclaration(
                            module.defs.path(callable.declaration).to_string(),
                        ),
                    ));
                }
                if generic_declarations.contains(&callable.declaration) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "a declaration cannot have both a monomorphic SIR body and concrete generic SIR instances"
                            .to_string(),
                    }));
                }
                if generic_templates.contains_key(&GenericTemplateId {
                    declaration: callable.declaration,
                }) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "a declaration with a generic semantic template header cannot also be a monomorphic SIR body"
                            .to_string(),
                    }));
                }
            }
            CallableInstance::ActorMember { type_args } => {
                let valid = if let SemCallableKind::HewActor(actor) = callable.kind {
                    actor_members.insert((actor, callable.declaration, type_args))
                        && module
                            .actor(actor)
                            .is_some_and(|actor| actor.bodies().any(|body| body == callable.id))
                } else {
                    false
                };
                if !valid {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "actor member lacks a unique declaration in its concrete actor"
                            .into(),
                    }));
                }
            }
            CallableInstance::ActorInterceptEntry { handler } => {
                let valid = if let SemCallableKind::HewActor(actor) = callable.kind {
                    module
                        .actor(actor)
                        .and_then(|actor| actor.handlers.get(*handler as usize))
                        .is_some_and(|handler| handler.callable == callable.id)
                } else {
                    false
                };
                if !valid {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "interceptor entry is not its actor's declared handler wrapper"
                            .into(),
                    }));
                }
            }
            CallableInstance::ActorSupervisorIntercept { layer } => {
                let valid = if let SemCallableKind::HewActor(actor) = callable.kind {
                    actor_interceptor_layers.insert((actor, *layer))
                        && module.actor(actor).is_some_and(|actor| {
                            actor.methods.contains(&callable.id)
                                && actor
                                    .interceptor_chain
                                    .get(*layer as usize)
                                    .and_then(crate::actor::local_actor_instance)
                                    .is_some_and(|supervisor| {
                                        module.defs.owner(callable.declaration)
                                            == Some(supervisor.nominal.declaration())
                                    })
                        })
                        && module.defs.kind(callable.declaration)
                            == hew_types::DeclarationKind::SupervisorMethod
                } else {
                    false
                };
                if !valid {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "supervisor interceptor lacks a unique layer in its child actor"
                            .into(),
                    }));
                }
            }
            CallableInstance::ActorConstruction { enclosing, .. } => {
                if module.callable(*enclosing).is_none()
                    || !matches!(callable.kind, SemCallableKind::HewDirect)
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "actor construction lacks its enclosing callable".into(),
                    }));
                }
            }
            CallableInstance::SupervisorChild { supervisor, child } => {
                if module
                    .supervisor(*supervisor)
                    .and_then(|supervisor| supervisor.children.get(*child as usize))
                    .is_none_or(|declared| declared.spawn != Some(callable.id))
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "supervisor child body is not its declared child's spawn callable"
                            .to_string(),
                    }));
                }
            }
            CallableInstance::SupervisorMember {
                supervisor,
                child,
                enclosing,
                ..
            } => {
                if module.callable(*enclosing).is_none()
                    || !module
                        .supervisor(*supervisor)
                        .and_then(|s| s.children.get(*child as usize))
                        .is_some_and(|c| c.is_set)
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "member constructor lacks its set declaration or enclosing body"
                            .into(),
                    }));
                }
            }
            CallableInstance::SupervisorIntensity { supervisor, window } => {
                if module.supervisor(*supervisor).is_none_or(|owner| {
                    let bound = if *window {
                        owner.window_ns
                    } else {
                        owner.max_restarts
                    };
                    bound != hew_hir::node::SupervisorBound::Evaluated(callable.id)
                }) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "intensity body differs from its declaration".into(),
                    }));
                }
            }
            CallableInstance::SupervisorSize {
                supervisor,
                child,
                maximum,
            } => {
                if module
                    .supervisor(*supervisor)
                    .and_then(|supervisor| supervisor.children.get(*child as usize))
                    .is_none_or(|declared| {
                        (if *maximum {
                            declared.max
                        } else {
                            declared.count
                        }) != Some(callable.id)
                    })
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "set size body differs from its declaration".into(),
                    }));
                }
            }
            CallableInstance::SupervisorBackoff { supervisor, child } => {
                if module.supervisor(*supervisor).is_none_or(|owner| {
                    let declared = match child {
                        None => owner.backoff,
                        Some(child) => owner
                            .children
                            .get(*child as usize)
                            .and_then(|declared| declared.backoff),
                    };
                    declared != Some(callable.id)
                }) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "backoff body is not its declaration's checked policy".into(),
                    }));
                }
            }
            CallableInstance::SupervisorStopBound { supervisor, child } => {
                if module
                    .supervisor(*supervisor)
                    .and_then(|supervisor| supervisor.children.get(*child as usize))
                    .is_none_or(|declared| {
                        declared.stop_deadline != crate::SemStopDeadline::Evaluated(callable.id)
                    })
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "stop bound body is not its declaration's checked bound".into(),
                    }));
                }
            }
            CallableInstance::EntryAdapter => {
                if module.entry_callable != Some(callable.id)
                    && !module
                        .test_entries
                        .iter()
                        .any(|entry| entry.callable == callable.id)
                {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "entry adapter is not a selected process entry".to_string(),
                    }));
                }
            }
            CallableInstance::Generic(key) => {
                generic_declarations.insert(callable.declaration);
                if monomorphic_declarations.contains(&callable.declaration) {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: "a declaration cannot have both a monomorphic SIR body and concrete generic SIR instances"
                            .to_string(),
                    }));
                }
                verify_generic_callable_instance(
                    module,
                    callable,
                    key,
                    &mut generic_instances,
                    &generic_templates,
                    diagnostics,
                );
            }
        }
        if !symbols.insert(callable.symbol.clone()) {
            diagnostics.push(module_diag(SirDiagnosticKind::DuplicateCallableSymbol(
                callable.symbol.clone(),
            )));
        }
        if callable.call_conv != SemCallConv::Default {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: "initial SIR direct-call domain requires Default call convention"
                    .to_string(),
            }));
        }
        let expected_kind = if matches!(callable.instance, CallableInstance::Closure(_)) {
            SemCallableKind::HewClosure
        } else if let SemCallableKind::HewActor(id) = callable.kind {
            match module.actor(id) {
                Some(actor) if actor.bodies().any(|body| body == callable.id) => {
                    SemCallableKind::HewActor(id)
                }
                _ => SemCallableKind::HewDirect,
            }
        } else {
            SemCallableKind::HewDirect
        };
        if callable.kind != expected_kind {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: "callable kind differs from its source instance contract".to_string(),
            }));
        }
        for (parameter, abi) in callable.signature.params.iter().enumerate() {
            if !is_supported_call_value(module, &abi.ty) {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                    callable: callable.id,
                    reason: format!(
                        "parameter {parameter} has type `{}` outside the owned-call SIR surface",
                        abi.ty.user_facing()
                    ),
                }));
            }
            if parameter == 0
                && (matches!(callable.instance, CallableInstance::Closure(_))
                    || matches!(callable.kind, SemCallableKind::HewActor(_)))
            {
                // The closure descriptor validates its exact receiver type,
                // access permission and ownership together.
                continue;
            }
            let expected_passing = match crate::OwnKind::of_ty(&abi.ty, &module.type_facts) {
                Ok(crate::OwnKind::Owned) if abi.passing == SemParamPassing::Consume => {
                    SemParamPassing::Consume
                }
                Ok(crate::OwnKind::Owned) => SemParamPassing::Borrow,
                Ok(crate::OwnKind::None) => SemParamPassing::ReadOnly,
                Ok(crate::OwnKind::Guaranteed) => {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: format!(
                            "parameter {parameter} concrete type facts produced the borrow-only Guaranteed kind"
                        ),
                    }));
                    continue;
                }
                Err(reason) => {
                    diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                        callable: callable.id,
                        reason: format!(
                            "parameter {parameter} has no exact ownership facts: {reason}"
                        ),
                    }));
                    continue;
                }
            };
            if abi.passing != expected_passing {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                    callable: callable.id,
                    reason: format!(
                        "parameter {parameter} has {:?} passing, expected {expected_passing:?}",
                        abi.passing
                    ),
                }));
            }
            if abi.caller_visible_projection
                && !is_var_self_receiver(&callable.signature, parameter)
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                    callable: callable.id,
                    reason: format!(
                        "parameter {parameter} has a caller-visible projection but is not a `var self` receiver its dual return hands back"
                    ),
                }));
            }
        }
        if !is_supported_call_return(module, &callable.signature.return_ty) {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: format!(
                    "return type `{}` is outside the initial scalar SIR callable domain",
                    callable.signature.return_ty.user_facing()
                ),
            }));
        }
        by_id.entry(callable.id).or_insert(callable);
    }

    let mut previous_root = None;
    for root in &module.root_unit_callables {
        if previous_root.is_some_and(|previous| previous >= *root) {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidRootCallable {
                callable: *root,
                reason: "root-unit callable IDs must be unique and table-ordered".to_string(),
            }));
        }
        previous_root = Some(*root);
        match by_id.get(root) {
            None => diagnostics.push(module_diag(SirDiagnosticKind::InvalidRootCallable {
                callable: *root,
                reason: "root-unit callable does not exist in the table".to_string(),
            })),
            Some(callable) if callable.source_origin != crate::FunctionSourceOrigin::RootUnit => {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidRootCallable {
                    callable: *root,
                    reason: "root-unit callable has non-root source provenance".to_string(),
                }));
            }
            Some(_) => {}
        }
    }
    if let Some(entry) = module.entry_callable {
        match by_id.get(&entry) {
            None => diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                callable: entry,
                reason: "entry callable does not exist in the table".to_string(),
            })),
            Some(callable)
                if callable.source_origin != crate::FunctionSourceOrigin::RootUnit
                    || !module.root_unit_callables.contains(&entry) =>
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                    callable: entry,
                    reason: "entry callable must be a listed root-unit callable".to_string(),
                }));
            }
            Some(callable)
                if !matches!(
                    callable.instance,
                    CallableInstance::Monomorphic | CallableInstance::EntryAdapter
                ) =>
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                    callable: entry,
                    reason:
                        "entry callable must be a monomorphic source body, not a generic instance"
                            .to_string(),
                }));
            }
            Some(_)
                if module.entry_exit_plan.as_ref().is_some_and(|plan| {
                    matches!(plan.action, hew_types::EntryExitAction::Result { .. })
                }) =>
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                    callable: entry,
                    reason: "Result entry actions are realized by the SIR entry adapter before verification"
                        .to_string(),
                }));
            }
            Some(callable) if !callable.signature.params.is_empty() => {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                    callable: entry,
                    reason: "entry callable must be parameterless for the native and WASI entry adapters"
                        .to_string(),
                }));
            }
            Some(callable)
                if callable.signature.return_ty != ResolvedTy::Unit
                    && !callable.signature.return_ty.is_integer() =>
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                    callable: entry,
                    reason: "entry callable must return unit or an integer exit status".to_string(),
                }));
            }
            Some(_) => {}
        }
    }
    if !module.test_entries.is_empty()
        && (module.entry_callable.is_some() || module.entry_exit_plan.is_some())
    {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
            callable: module.test_entries[0].callable,
            reason: "test dispatcher conflicts with a process entry".into(),
        }));
    }
    let mut test_declarations = BTreeSet::new();
    for test in &module.test_entries {
        let invalid = if !test_declarations.insert(test.declaration) {
            Some("duplicate test declaration")
        } else if matches!(test.action, hew_types::EntryExitAction::Result { .. }) {
            Some("Result test entry lacks a semantic exit adapter")
        } else {
            match by_id.get(&test.callable) {
                None => Some("selected test callable is absent"),
                Some(callable)
                    if callable.declaration != test.declaration
                        || callable.source_origin == crate::FunctionSourceOrigin::Unknown
                        || (callable.source_origin == crate::FunctionSourceOrigin::RootUnit
                            && !module.root_unit_callables.contains(&test.callable)) =>
                {
                    Some("selected test callable has wrong source declaration or provenance")
                }
                Some(callable) if !callable.signature.params.is_empty() => {
                    Some("selected test callable is not parameterless")
                }
                Some(callable)
                    if callable.signature.return_ty != ResolvedTy::Unit
                        && !callable.signature.return_ty.is_integer() =>
                {
                    Some("selected test callable has unsupported exit type")
                }
                Some(_) => None,
            }
        };
        if let Some(reason) = invalid {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidEntryCallable {
                callable: test.callable,
                reason: reason.into(),
            }));
        }
    }
    CallableContext {
        defs: &module.defs,
        by_id,
        closures: &module.closures,
        callable_specializations: &module.callable_specializations,
        actors: &module.actors,
        supervisors: &module.supervisors,
        vtables: &module.vtables,
        offloads: &module.offloads,
        release_effects,
    }
}

/// Collect and verify body-free semantic template headers before checking
/// concrete generic callable bodies.
fn verify_generic_template_headers<'a>(
    module: &'a SemModule,
    diagnostics: &mut Vec<SirDiagnostic>,
) -> BTreeMap<GenericTemplateId, &'a SemGenericTemplate> {
    let mut templates = BTreeMap::new();
    for template in &module.generic_templates {
        let name = module.defs.path(template.id.declaration).to_string();
        if template.signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidGenericTemplate {
                template: name.clone(),
                reason: "Hew templates require the explicit recoverable fault ABI".into(),
            }));
        }
        if template.type_params.is_empty() {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidGenericTemplate {
                template: name.clone(),
                reason: "a generic template header must retain at least one type parameter"
                    .to_string(),
            }));
        }
        let mut type_params = HashSet::default();
        for parameter in &template.type_params {
            if !type_params.insert(parameter) {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidGenericTemplate {
                    template: name.clone(),
                    reason: format!("type parameter `{parameter}` occurs more than once"),
                }));
            }
        }
        for (index, parameter) in template.signature.params.iter().enumerate() {
            if !matches!(
                parameter.passing,
                SemParamPassing::ReadOnly | SemParamPassing::Consume
            ) || (parameter.caller_visible_projection
                && !is_var_self_receiver(&template.signature, index))
            {
                diagnostics.push(module_diag(SirDiagnosticKind::InvalidGenericTemplate {
                    template: name.clone(),
                    reason: format!(
                        "template parameter {index} must retain a declared read or consume contract without a caller-visible projection"
                    ),
                }));
            }
        }
        if templates.insert(template.id.clone(), template).is_some() {
            diagnostics.push(module_diag(SirDiagnosticKind::DuplicateGenericTemplate(
                name,
            )));
        }
    }
    templates
}

/// Inference can strengthen only an ordinary borrowed slot. All other
/// parts of the declared contract must survive substitution exactly.
fn admits_direct_signature(
    module: &SemModule,
    declared: &crate::SemSignature,
    actual: &crate::SemSignature,
) -> bool {
    declared.failure_domain == actual.failure_domain
        && declared.return_ty == actual.return_ty
        && declared.params.len() == actual.params.len()
        && declared.params.iter().zip(&actual.params).all(|(a, b)| {
            a == b
                || (a.ty == b.ty
                    && a.passing == SemParamPassing::Borrow
                    && b.passing == SemParamPassing::Consume
                    && !a.caller_visible_projection
                    && !b.caller_visible_projection
                    && module.type_facts.get(&a.ty).is_some_and(|row| {
                        row.class == hew_types::ValueClass::CowValue
                            && row.clone != hew_types::CloneKind::None
                    }))
        })
}

/// Verify the semantic identity of one concrete SIR generic body.
///
/// Verify concrete semantic type arguments and substituted borrow contracts
/// before physical MIR chooses storage or ABI details.
fn verify_generic_callable_instance(
    module: &SemModule,
    callable: &SemCallable,
    key: &SirInstanceKey,
    seen: &mut HashSet<SirInstanceKey>,
    templates: &BTreeMap<GenericTemplateId, &SemGenericTemplate>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    if key.template.declaration != callable.declaration {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance template declaration does not match callable provenance"
                .to_string(),
        }));
    }
    if key.type_args.is_empty() {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance has no semantic type arguments".to_string(),
        }));
    }
    if !seen.insert(key.clone()) {
        diagnostics.push(module_diag(SirDiagnosticKind::DuplicateCallableInstance(
            format!(
                "{}<{}>",
                module.defs.path(key.template.declaration),
                key.type_args
                    .iter()
                    .map(|ty| ty.user_facing().to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
        )));
    }
    for (index, argument) in key.type_args.iter().enumerate() {
        if !is_supported_instance_type_arg(module, argument) {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason: format!(
                    "generic semantic type argument {index} `{}` has no concrete SIR value contract",
                    argument.user_facing()
                ),
            }));
        }
    }
    let Some(template) = templates.get(&key.template).copied() else {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance has no body-free semantic template header".to_string(),
        }));
        return;
    };
    if callable.function != template.function {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance source item provenance does not match its semantic template header"
                .to_string(),
        }));
    }
    if callable.source_origin != template.source_origin {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance source origin does not match its semantic template header"
                .to_string(),
        }));
    }
    if key.type_args.len() != template.type_params.len() {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: format!(
                "generic instance carries {} type argument(s), but template `{}` requires {}",
                key.type_args.len(),
                module.defs.path(template.id.declaration),
                template.type_params.len()
            ),
        }));
        return;
    }
    let expected_signature = match template
        .instantiate_signature(key, |ty| crate::OwnKind::of_ty(ty, &module.type_facts))
    {
        Ok(signature) => signature,
        Err(reason) => {
            diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
                callable: callable.id,
                reason,
            }));
            return;
        }
    };
    if !admits_direct_signature(module, &expected_signature, &callable.signature) {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason: "generic instance signature does not equal its semantic template signature after substitution"
                .to_string(),
        }));
    }
    let expected_symbol = template.instance_symbol(callable.id);
    if callable.symbol != expected_symbol {
        diagnostics.push(module_diag(SirDiagnosticKind::InvalidCallable {
            callable: callable.id,
            reason:
                "generic instance emitted symbol is not the derived projection of its semantic key"
                    .to_string(),
        }));
    }
}

fn verify_function_callable_identity(
    function: &SemFunction,
    callable_context: Option<&CallableContext<'_>>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let Some(callable_context) = callable_context else {
        return;
    };
    let Some(callable) = callable_context.callable(function.callable) else {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::MissingFunctionCallable {
                declaration: callable_context.defs.path(function.declaration).to_string(),
            },
        ));
        return;
    };
    let function_params = function.params.iter().map(|parameter| &parameter.ty);
    let callable_params = callable
        .signature
        .params
        .iter()
        .map(|parameter| &parameter.ty);
    let identity_matches = callable.function == function.id
        && callable.declaration == function.declaration
        && callable.symbol == function.name
        && callable.source_origin == function.source_origin
        && callable_params.eq(function_params)
        && callable.signature.return_ty == function.return_ty;
    if !identity_matches {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::FunctionCallableMismatch {
                callable: function.callable,
                reason: "function identity, provenance, or SSA signature differs from its resolved callable"
                    .to_string(),
            },
        ));
    }
}

fn closure_for_body<'a>(
    function: &SemFunction,
    context: Option<&CallableContext<'a>>,
) -> Result<&'a crate::SemClosure, String> {
    context
        .and_then(|context| {
            context.closures.iter().find(|closure| {
                closure
                    .entries
                    .iter()
                    .any(|entry| entry.body == function.callable)
            })
        })
        .ok_or_else(|| "capture access has no concrete closure body descriptor".to_string())
}

fn verify_capture_places(
    function: &SemFunction,
    context: Option<&CallableContext<'_>>,
) -> Result<(), String> {
    let places = function
        .places
        .iter()
        .filter(|place| matches!(place.origin, crate::PlaceOrigin::Capture { .. }))
        .collect::<Vec<_>>();
    let closure = closure_for_body(function, context);
    if places.is_empty()
        && closure
            .as_ref()
            .map_or(true, |closure| closure.fields.is_empty())
    {
        return Ok(());
    }
    let closure = closure?;
    let receiver = function
        .params
        .first()
        .ok_or_else(|| "capture places have no environment receiver".to_string())?;
    if receiver.ty != closure.ty || places.len() != closure.fields.len() {
        return Err("capture places differ from the complete environment descriptor".to_string());
    }
    for (index, (place, field)) in places.into_iter().zip(&closure.fields).enumerate() {
        let index = u32::try_from(index).map_err(|_| "capture index exceeds u32".to_string())?;
        if place.id != crate::PlaceId(index)
            || place.ty != field.ty
            || place.origin
                != (crate::PlaceOrigin::Capture {
                    environment: receiver.value,
                    field: index,
                })
        {
            return Err(
                "capture place identity, type or receiver differs from its descriptor".to_string(),
            );
        }
    }
    Ok(())
}

fn verify_capture_operation(
    function: &SemFunction,
    operation: &SemOp,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    context: Option<&CallableContext<'_>>,
) -> Option<Result<(), String>> {
    let (place, stored, borrowed, takes) = match &operation.kind {
        SemOpKind::LoadCopy { place } => (*place, None, false, false),
        SemOpKind::LoadTake { place } => (*place, None, false, true),
        SemOpKind::LoadBorrow { place } => (*place, None, true, false),
        SemOpKind::StoreAssign { place, value } | SemOpKind::StoreInit { place, value } => {
            (*place, Some(value), false, false)
        }
        _ => return None,
    };
    Some((|| {
        let closure = closure_for_body(function, context)?;
        let decl = function
            .places
            .iter()
            .find(|decl| decl.id == place)
            .ok_or_else(|| "capture operation names an unknown place".to_string())?;
        let crate::PlaceOrigin::Capture { field, .. } = decl.origin else {
            return Err("capture operation requires an environment-owned place".to_string());
        };
        let field = closure
            .fields
            .get(field as usize)
            .ok_or_else(|| "capture operation names an unknown environment field".to_string())?;
        let (_, _, capabilities) = crate::callable_parts(&closure.ty)?;
        if let Some(value) = stored {
            if field.access != hew_types::ClosureCaptureAccess::Var
                || capabilities.call == hew_types::CallableCallMode::Read
            {
                return Err("capture assignment requires private mutable access".to_string());
            }
            if !operation.results.is_empty() || types.get(&value.value) != Some(&decl.ty) {
                return Err(
                    "capture assignment must consume one exact field value with no result"
                        .to_string(),
                );
            }
            return Ok(());
        }
        let [result] = operation.results.as_slice() else {
            return Err("capture load must produce exactly one field value".to_string());
        };
        if result.ty != decl.ty {
            return Err("capture load changes its field type".to_string());
        }
        if borrowed {
            if result.own != OwnKind::Guaranteed {
                return Err(
                    "capture loan requires its exact environment and an owning field".to_string(),
                );
            }
        } else if takes {
            // A call-once body may consume its field. A body with private
            // mutable access may take the field for one mutation and must
            // re-initialize it before it exits; the lifetime rules own that.
            let consumes = capabilities.call == hew_types::CallableCallMode::Once
                && field.consumption == hew_types::ClosureCaptureConsumption::Consumed;
            let mutates = field.access == hew_types::ClosureCaptureAccess::Var
                && capabilities.call != hew_types::CallableCallMode::Read;
            if !consumes && !mutates {
                return Err(
                    "taking a capture requires a consuming field in a call-once body or \
                     private mutable access"
                        .to_string(),
                );
            }
        } else if facts
            .get(&decl.ty)
            .is_none_or(|row| row.clone == hew_types::CloneKind::None)
        {
            return Err("capture field has no copy operation".to_string());
        }
        Ok(())
    })())
}

/// Where the receiver walk of [`callable_mutation_permitted`] settles.
#[derive(Clone, Copy)]
enum MutationRoot {
    Admitted,
    Refused,
    /// A block argument: admitted exactly when every incoming edge passes an
    /// admitted operand.
    BlockArg(ValueId),
}

fn callable_mutation_permitted(
    function: &SemFunction,
    value: ValueId,
    context: Option<&CallableContext<'_>>,
) -> bool {
    let arg = match mutation_root(function, value, context) {
        MutationRoot::Admitted => return true,
        MutationRoot::Refused => return false,
        MutationRoot::BlockArg(arg) => arg,
    };
    // Greatest fixed point over the function's block arguments: assume every
    // argument admitted, then refuse any argument some incoming edge feeds a
    // refused operand, until nothing changes. A loop's back edge that only
    // forwards the argument it started from therefore stays admitted exactly
    // when the other incoming edges are.
    let mut incoming = Vec::new();
    for block in &function.blocks {
        block.terminator.visit_successors(|edge| {
            let Some(target) = function.blocks.iter().find(|block| block.id == edge.target) else {
                return;
            };
            for (param, operand) in target.args.iter().zip(&edge.args) {
                incoming.push((param.value, mutation_root(function, operand.value, context)));
            }
        });
    }
    let mut refused = HashSet::default();
    loop {
        let mut changed = false;
        for (param, root) in &incoming {
            let admitted = match root {
                MutationRoot::Admitted => true,
                MutationRoot::Refused => false,
                MutationRoot::BlockArg(source) => !refused.contains(source),
            };
            if !admitted && refused.insert(*param) {
                changed = true;
            }
        }
        if !changed {
            return !refused.contains(&arg);
        }
    }
}

/// Whether `place` is a closure capture the running body may mutate: a
/// `var` field of a closure that is not read-only.
fn capture_grants_mutation(
    function: &SemFunction,
    place: crate::PlaceId,
    context: Option<&CallableContext<'_>>,
) -> bool {
    let Ok(closure) = closure_for_body(function, context) else {
        return false;
    };
    function
        .places
        .iter()
        .find(|decl| decl.id == place)
        .is_some_and(|decl| {
            let crate::PlaceOrigin::Capture { field, .. } = decl.origin else {
                return false;
            };
            closure
                .fields
                .get(field as usize)
                .is_some_and(|field| field.access == hew_types::ClosureCaptureAccess::Var)
                && crate::callable_parts(&closure.ty)
                    .is_ok_and(|(_, _, caps)| caps.call != hew_types::CallableCallMode::Read)
        })
}

fn mutation_root(
    function: &SemFunction,
    value: ValueId,
    context: Option<&CallableContext<'_>>,
) -> MutationRoot {
    let verdict = |admitted: bool| {
        if admitted {
            MutationRoot::Admitted
        } else {
            MutationRoot::Refused
        }
    };
    let mut value = value;
    let mut visited = HashSet::default();
    loop {
        if !visited.insert(value) {
            return MutationRoot::Refused;
        }
        if let Some((index, _)) = function
            .params
            .iter()
            .enumerate()
            .find(|(_, param)| param.value == value)
        {
            return verdict(
                context
                    .and_then(|context| context.param_passing(function.callable, index))
                    .is_some_and(|passing| {
                        matches!(
                            passing,
                            SemParamPassing::BorrowMut | SemParamPassing::Consume
                        )
                    }),
            );
        }
        if function
            .blocks
            .iter()
            .flat_map(|block| &block.args)
            .any(|arg| arg.value == value)
        {
            return MutationRoot::BlockArg(value);
        }
        let Some(operation) = function
            .blocks
            .iter()
            .flat_map(crate::SemBlock::operations)
            .find(|operation| operation.results.iter().any(|result| result.id == value))
        else {
            // Call results are fresh owned values on their normal continuation.
            return verdict(function.blocks.iter().any(|block| {
                let mut found = false;
                block.terminator.visit_results(|result| {
                    found |= result.id == value && result.own == OwnKind::Owned;
                });
                found
            }));
        };
        if let SemOpKind::LoadBorrow { place, .. } = operation.kind {
            if let Ok((root, _)) = crate::projection::place_path(&function.places, place) {
                match root {
                    crate::OwnerRoot::Value(root) => {
                        value = root;
                        continue;
                    }
                    crate::OwnerRoot::Local(_) | crate::OwnerRoot::Session(_) => {
                        return MutationRoot::Admitted;
                    }
                }
            }
            return verdict(capture_grants_mutation(function, place, context));
        }
        if let Some(crate::PlaceBase::Value(parent)) = operation.kind.borrow_parent() {
            value = parent;
            continue;
        }
        // A bit-copy part taken apart from an aggregate is admitted exactly
        // when the aggregate is, such as an element an indexed write opened.
        if let SemOpKind::Destructure { aggregate, .. } = &operation.kind {
            if operation
                .results
                .iter()
                .any(|result| result.id == value && result.own == OwnKind::None)
            {
                value = aggregate.value;
                continue;
            }
        }
        // An owned value: no other holder shares it. A copy read from a
        // place is not admitted: calling it would change the copy and leave
        // the place unchanged.
        return verdict(
            operation
                .results
                .iter()
                .any(|result| result.id == value && result.own == OwnKind::Owned),
        );
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "verifies one indirect invocation and its ownership edges"
)]
fn verify_indirect_call(
    function: &SemFunction,
    terminator: &SemTerminator,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    failure_paths: &mut FailurePaths<'_>,
    context: Option<&CallableContext<'_>>,
) -> Result<(), String> {
    let SemTerminator::IndirectCall {
        targets,
        specialization,
        callee,
        signature,
        args,
        result,
        normal,
        unwind,
        ..
    } = terminator
    else {
        unreachable!()
    };
    if !matches!(unwind, crate::CallUnwind::Cleanup(edge) if failure_paths.matches_exit(edge, None))
    {
        return Err(
            "indirect call requires cleanup that propagates the original fault".to_string(),
        );
    }
    let ty = types
        .get(&callee.operand.value)
        .ok_or_else(|| "indirect call has no typed receiver".to_string())?;
    let (_, _, capabilities) = crate::callable_parts(ty)?;
    let invocation_ty = match specialization {
        Some(id) => ty
            .instantiate_callable(
                context
                    .and_then(|context| context.callable_specializations.get(id.0 as usize))
                    .ok_or_else(|| "indirect call has no canonical specialization".to_string())?,
            )
            .ok_or_else(|| {
                "indirect specialization disagrees with its quantified signature".to_string()
            })?,
        None if !matches!(ty, ResolvedTy::GenericCallable { .. }) => ty.clone(),
        None => return Err("generic indirect call has no specialization".to_string()),
    };
    if OwnKind::of_ty(ty, facts) != Ok(OwnKind::Owned)
        || signature != &crate::callable_value_signature(&invocation_ty, facts)?
    {
        return Err("indirect call differs from its exact callable type and signature".to_string());
    }
    if !targets.may_be_unknown && targets.known.is_empty() {
        return Err("closed indirect call has no callable target".into());
    }
    for id in &targets.known {
        let target = context
            .and_then(|context| context.callable(*id))
            .ok_or_else(|| "indirect call target is absent from its module".to_string())?;
        let receiver = usize::from(matches!(
            target.instance,
            crate::CallableInstance::Closure(_)
        ));
        if target.signature.params.get(receiver..) != Some(signature.params.as_slice())
            || target.signature.return_ty != signature.return_ty
        {
            return Err("indirect call target differs from its invocation signature".into());
        }
    }
    let decision = match capabilities.call {
        hew_types::CallableCallMode::Read => crate::BoundaryDecision::Borrow,
        hew_types::CallableCallMode::Var => crate::BoundaryDecision::BorrowMut,
        hew_types::CallableCallMode::Once => crate::BoundaryDecision::Move,
    };
    if callee.decision != decision {
        return Err(
            "indirect receiver transfer differs from its invocation capability".to_string(),
        );
    }
    if capabilities.call == hew_types::CallableCallMode::Var
        && !callable_mutation_permitted(function, callee.operand.value, context)
    {
        return Err(
            "mutable invocation requires an owned receiver or a proved private mutable loan"
                .to_string(),
        );
    }
    if args.len() != signature.params.len() {
        return Err("indirect call argument count differs from its signature".to_string());
    }
    for (arg, param) in args.iter().zip(&signature.params) {
        let expected = match param.passing {
            SemParamPassing::ReadOnly => crate::BoundaryDecision::Copy,
            SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
            SemParamPassing::BorrowMut => crate::BoundaryDecision::BorrowMut,
            SemParamPassing::Consume => crate::BoundaryDecision::Move,
        };
        if arg.decision != expected || types.get(&arg.operand.value) != Some(&param.ty) {
            return Err(
                "indirect call argument type or transfer differs from its signature".to_string(),
            );
        }
    }
    if normal.is_none() != (signature.return_ty == ResolvedTy::Never) {
        return Err("indirect call normal edge differs from its return type".to_string());
    }
    match result {
        crate::CallResult::Value(value)
            if value.ty == signature.return_ty && value.ty != ResolvedTy::Unit =>
        {
            Ok(())
        }
        crate::CallResult::Unit if signature.return_ty == ResolvedTy::Unit => Ok(()),
        crate::CallResult::Never if signature.return_ty == ResolvedTy::Never => Ok(()),
        _ => Err("indirect call result differs from its signature".to_string()),
    }
}

/// A dynamic dispatch agrees with every table that can reach it.
///
/// The slot index is the checker's, so the verifier's job is to prove the
/// erased boundary is the one each published implementation of that trait
/// object was admitted under: the same receiver transfer, the same argument
/// ABI and the same result. A trait object with no published table has no
/// erasure in the program, so no value ever reaches the dispatch; the call
/// is well formed and never executes.
fn verify_dyn_call(
    terminator: &SemTerminator,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    failure_paths: &mut FailurePaths<'_>,
    context: Option<&CallableContext<'_>>,
) -> Result<(), String> {
    let SemTerminator::DynCall {
        receiver,
        slot,
        method,
        effect,
        signature,
        args,
        result,
        normal,
        unwind,
        ..
    } = terminator
    else {
        unreachable!()
    };
    if signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
        return Err("dynamic dispatch requires the recoverable fault ABI".into());
    }
    if !matches!(unwind, crate::CallUnwind::Cleanup(edge) if failure_paths.matches_exit(edge, None))
    {
        return Err(
            "dynamic dispatch requires cleanup that propagates the original fault".to_string(),
        );
    }
    verify_dyn_boundary(receiver, *slot, *method, signature, types, facts, context)?;
    if let Some(context) = context {
        let ty = &types[&receiver.operand.value];
        if context
            .vtables_for(ty)
            .flat_map(|table| &table.slots)
            .filter(|published| published.slot == *slot)
            .any(|published| published.effect != *effect)
        {
            return Err("dynamic dispatch effect differs from the declared slot".into());
        }
    }
    if args.len() != signature.params.len() {
        return Err("dynamic dispatch argument count differs from its signature".to_string());
    }
    for (arg, param) in args.iter().zip(&signature.params) {
        let expected = match param.passing {
            SemParamPassing::ReadOnly => crate::BoundaryDecision::Copy,
            SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
            SemParamPassing::BorrowMut => crate::BoundaryDecision::BorrowMut,
            SemParamPassing::Consume => crate::BoundaryDecision::Move,
        };
        if arg.decision != expected || types.get(&arg.operand.value) != Some(&param.ty) {
            return Err(
                "dynamic dispatch argument type or transfer differs from its signature".to_string(),
            );
        }
    }
    if normal.is_none() != (signature.return_ty == ResolvedTy::Never) {
        return Err("dynamic dispatch normal edge differs from its return type".to_string());
    }
    match result {
        crate::CallResult::Value(value)
            if value.ty == signature.return_ty && value.ty != ResolvedTy::Unit =>
        {
            Ok(())
        }
        crate::CallResult::Unit if signature.return_ty == ResolvedTy::Unit => Ok(()),
        crate::CallResult::Never if signature.return_ty == ResolvedTy::Never => Ok(()),
        _ => Err("dynamic dispatch result differs from its signature".to_string()),
    }
}

fn verify_dyn_boundary(
    receiver: &crate::BoundaryOperand,
    slot: u32,
    method: hew_types::DefId,
    signature: &crate::SemSignature,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    context: Option<&CallableContext<'_>>,
) -> Result<(), String> {
    if signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
        return Err("dynamic dispatch requires the recoverable fault ABI".into());
    }
    let ty = types
        .get(&receiver.operand.value)
        .ok_or_else(|| "dynamic dispatch has no typed receiver".to_string())?;
    if !matches!(ty, ResolvedTy::TraitObject { .. })
        || OwnKind::of_ty(ty, facts) != Ok(OwnKind::Owned)
    {
        return Err("dynamic dispatch requires an owned trait-object receiver".to_string());
    }
    crate::model::require_dyn_trait_ids(ty)?;
    let context = context
        .ok_or_else(|| "dynamic dispatch requires its module's dispatch tables".to_string())?;
    let own_tables = context.vtables_for(ty);
    for table in own_tables {
        let published = table
            .slots
            .iter()
            .find(|published| published.slot == slot)
            .ok_or_else(|| {
                format!(
                    "`{}` publishes no slot {slot} for `{}`",
                    table.concrete_ty.user_facing(),
                    ty.user_facing()
                )
            })?;
        if published.method != method {
            return Err(format!(
                "dynamic dispatch of `{}` names slot {slot}, which `{}` fills with `{}`",
                context.defs.path(method),
                table.concrete_ty.user_facing(),
                context.defs.path(published.method)
            ));
        }
        let expected = match published.receiver {
            SemParamPassing::ReadOnly => crate::BoundaryDecision::Copy,
            SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
            SemParamPassing::BorrowMut => crate::BoundaryDecision::BorrowMut,
            SemParamPassing::Consume => crate::BoundaryDecision::Move,
        };
        if receiver.decision != expected || &published.signature != signature {
            return Err(format!(
                "dynamic dispatch of slot {slot} differs from the boundary `{}` was erased under",
                table.concrete_ty.user_facing()
            ));
        }
    }
    Ok(())
}

#[expect(
    clippy::too_many_lines,
    reason = "one construction contract per callable-shaped operation"
)]
fn verify_callable_operation(
    function: &SemFunction,
    operation: &SemOp,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    context: Option<&CallableContext<'_>>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    if !matches!(
        operation.kind,
        SemOpKind::FunctionMake { .. }
            | SemOpKind::ClosureMake { .. }
            | SemOpKind::GeneratorMake { .. }
            | SemOpKind::GeneratorCoerce { .. }
            | SemOpKind::CallableCoerce { .. }
            | SemOpKind::DynMake { .. }
            | SemOpKind::TaskInvoke { .. }
    ) {
        return;
    }
    let [result] = operation.results.as_slice() else {
        return;
    };
    let checked = (|| {
        let context = context.ok_or_else(|| {
            "callable construction requires its module's semantic contract".to_string()
        })?;
        match &operation.kind {
            SemOpKind::TaskInvoke {
                callee, signature, ..
            } => match callee {
                crate::InvocationCallee::Direct(id) => {
                    let target = context
                        .callable(*id)
                        .ok_or("prepared direct call has no target")?;
                    if target.kind != SemCallableKind::HewDirect
                        || target.signature.hands_back_receiver()
                        || &target.signature != signature
                    {
                        return Err(
                            "prepared direct call differs from its declaration signature".into(),
                        );
                    }
                }
                crate::InvocationCallee::Mutable {
                    target,
                    receiver,
                    update,
                } => {
                    let target = context
                        .callable(*target)
                        .ok_or("prepared mutable target is absent")?;
                    let mut expected = target.signature.clone();
                    let output = expected
                        .erased_return_ty(crate::SemParamPassing::BorrowMut, facts)?
                        .clone();
                    let parameter = expected.params.remove(0);
                    expected.return_ty = output;
                    if !target.signature.hands_back_receiver()
                        || target.kind != SemCallableKind::HewDirect
                        || &expected != signature
                        || types.get(&receiver.operand.value) != Some(&parameter.ty)
                        || receiver.decision != crate::BoundaryDecision::BorrowMut
                        || !callable_mutation_permitted(
                            function,
                            receiver.operand.value,
                            Some(context),
                        )
                        || (*update == hew_types::ReceiverUpdate::Staged
                            && facts
                                .get(&hew_types::TypeInstanceKey(parameter.ty))
                                .is_none_or(|facts| facts.clone == hew_types::CloneKind::None))
                    {
                        return Err(
                            "prepared mutable call differs from its checked receiver contract"
                                .into(),
                        );
                    }
                }
                crate::InvocationCallee::Dyn {
                    receiver,
                    slot,
                    method,
                } => {
                    verify_dyn_boundary(
                        receiver,
                        *slot,
                        *method,
                        signature,
                        types,
                        facts,
                        Some(context),
                    )?;
                    if receiver.decision == crate::BoundaryDecision::BorrowMut
                        && !callable_mutation_permitted(
                            function,
                            receiver.operand.value,
                            Some(context),
                        )
                    {
                        return Err("prepared mutable dispatch lacks a writable receiver".into());
                    }
                }
                crate::InvocationCallee::Indirect {
                    receiver,
                    specialization,
                } => {
                    let ty = types
                        .get(&receiver.operand.value)
                        .ok_or("prepared indirect call has no receiver type")?;
                    let invocation = match specialization {
                        Some(id) => ty
                            .instantiate_callable(
                                context
                                    .callable_specializations
                                    .get(id.0 as usize)
                                    .ok_or("prepared indirect call has no specialization")?,
                            )
                            .ok_or("prepared specialization differs from its scheme")?,
                        None if !matches!(ty, ResolvedTy::GenericCallable { .. }) => ty.clone(),
                        None => return Err("prepared generic call lacks a specialization".into()),
                    };
                    if &crate::callable_value_signature(&invocation, facts)? != signature {
                        return Err(
                            "prepared indirect call differs from its callable signature".into()
                        );
                    }
                    let (_, _, capabilities) = crate::callable_parts(ty)?;
                    let expected = match capabilities.call {
                        hew_types::CallableCallMode::Read => crate::BoundaryDecision::Borrow,
                        hew_types::CallableCallMode::Var => crate::BoundaryDecision::BorrowMut,
                        hew_types::CallableCallMode::Once => crate::BoundaryDecision::Move,
                    };
                    if receiver.decision != expected
                        || (capabilities.call == hew_types::CallableCallMode::Var
                            && !callable_mutation_permitted(
                                function,
                                receiver.operand.value,
                                Some(context),
                            ))
                    {
                        return Err("prepared receiver differs from its callable capability".into());
                    }
                }
            },
            SemOpKind::FunctionMake { callable } => {
                let target = context
                    .callable(*callable)
                    .ok_or_else(|| "function value has no exact callable target".to_string())?;
                if target.kind != SemCallableKind::HewDirect {
                    return Err(
                        "a closure body cannot be exposed without its environment".to_string()
                    );
                }
                let ResolvedTy::Function { capabilities, .. } = &result.ty else {
                    return Err(
                        "a function value requires a capture-free function type".to_string()
                    );
                };
                if *capabilities != hew_types::CallableCapabilities::FUNCTION_ITEM
                    || crate::callable_value_signature(&result.ty, facts)? != target.signature
                {
                    return Err(
                        "function value signature or capabilities differ from its exact target"
                            .to_string(),
                    );
                }
            }
            SemOpKind::ClosureMake { closure, fields } => {
                let descriptor = context
                    .closures
                    .get(closure.0 as usize)
                    .filter(|descriptor| descriptor.id == *closure)
                    .ok_or_else(|| {
                        "closure construction has no canonical environment descriptor".to_string()
                    })?;
                if descriptor.instance.enclosing != function.callable
                    || descriptor.ty != result.ty
                    || fields.len() != descriptor.fields.len()
                {
                    return Err("closure construction disagrees with its enclosing instance, type or field count".to_string());
                }
                for (value, field) in fields.iter().zip(&descriptor.fields) {
                    if types.get(&value.value) != Some(&field.ty) {
                        return Err(
                            "closure construction changes a captured field type".to_string()
                        );
                    }
                }
            }
            SemOpKind::GeneratorMake { closure, callable } => {
                let descriptor = context
                    .closures
                    .get(closure.0 as usize)
                    .filter(|descriptor| descriptor.id == *closure)
                    .ok_or("generator has no exact producer environment")?;
                let (_, returned) = crate::generator_parts(&result.ty)
                    .ok_or("generator construction has no checked generator type")?;
                let (params, output, capabilities) = crate::callable_parts(&descriptor.ty)?;
                if types.get(&callable.value) != Some(&descriptor.ty)
                    || descriptor.generator_type.as_ref() != Some(&result.ty)
                    || output != returned
                    || !params.is_empty()
                    || capabilities.call != hew_types::CallableCallMode::Once
                {
                    return Err("generator construction changes its producer contract".into());
                }
            }
            SemOpKind::GeneratorCoerce { source } => {
                let source_ty = types
                    .get(&source.value)
                    .ok_or("generator coercion has no input definition")?;
                crate::verify_generator_coercion(source_ty, &result.ty, facts)?;
            }
            SemOpKind::CallableCoerce {
                source,
                specialization,
            } => {
                let source_ty = types
                    .get(&source.value)
                    .ok_or_else(|| "callable coercion has no input definition".to_string())?;
                if let Some(id) = specialization {
                    let instantiated = source_ty
                        .instantiate_callable(
                            context
                                .callable_specializations
                                .get(id.0 as usize)
                                .ok_or_else(|| {
                                    "callable coercion has no canonical specialization".to_string()
                                })?,
                        )
                        .ok_or_else(|| {
                            "callable specialization disagrees with its scheme".to_string()
                        })?;
                    crate::verify_callable_coercion(&instantiated, &result.ty, facts)?;
                } else {
                    crate::verify_callable_coercion(source_ty, &result.ty, facts)?;
                }
            }
            SemOpKind::DynMake { vtable, value } => {
                let table = context
                    .vtable(*vtable)
                    .ok_or_else(|| "erasure has no canonical dispatch table".to_string())?;
                if result.ty != table.dyn_ty {
                    return Err("erasure result differs from its table's trait object".into());
                }
                if types.get(&value.value) != Some(&table.concrete_ty) {
                    return Err("erasure input differs from its table's concrete type".into());
                }
            }
            _ => unreachable!("selected callable construction operation"),
        }
        if result.own != crate::OwnKind::Owned {
            return Err(
                "a callable value must carry its environment ownership obligation".to_string(),
            );
        }
        Ok(())
    })();
    if let Err(reason) = checked {
        invalid_operation(function, operation.id, reason, diagnostics);
    }
}

fn is_initial_scalar(ty: &ResolvedTy) -> bool {
    ty.is_integer()
        || ty.is_float()
        || matches!(
            ty,
            ResolvedTy::Bool | ResolvedTy::Char | ResolvedTy::Duration | ResolvedTy::Instant
        )
}

fn is_initial_call_value(ty: &ResolvedTy) -> bool {
    matches!(ty, ResolvedTy::Unit)
        || crate::generator_parts(ty).is_some()
        || is_initial_scalar(ty)
        // A lambda actor handle is an addressable pid like any other actor
        // handle: it has no source declaration to match against
        // `module.actors`, so it names its own value contract here.
        || ty.is_builtin(hew_types::BuiltinType::ActorFn)
        || ty.is_builtin(hew_types::BuiltinType::NodeId)
        || ty.is_builtin(hew_types::BuiltinType::Location)
        || matches!(
            ty,
            ResolvedTy::Pointer { .. } | ResolvedTy::Borrow { .. } | ResolvedTy::String | ResolvedTy::Bytes | ResolvedTy::Task(_) | ResolvedTy::Array(_, _)
        )
}

/// Value types physical MIR can realize without borrowing, drops, allocation,
/// or layout-dependent semantics.
///
/// SIR retains tuples as abstract values; this predicate merely bounds the
/// semantic domain to recursively `BitCopy` scalar elements until the
/// ownership/layout layer owns aggregate resource realization.
fn is_initial_value_type(ty: &ResolvedTy) -> bool {
    is_initial_scalar(ty)
        || matches!(ty, ResolvedTy::Tuple(elements)
            if elements.iter().all(is_initial_value_type))
}

/// Whether a type argument keying a SIR generic instance names a concrete
/// type. `()` (a `gen fn` with no final return) and `Never` (a diverging
/// instance) are types SIR never passes as values, so they owe no call-value
/// contract; every other argument does.
fn is_supported_instance_type_arg(module: &SemModule, ty: &ResolvedTy) -> bool {
    matches!(ty, ResolvedTy::Unit | ResolvedTy::Never) || is_supported_call_value(module, ty)
}

fn is_supported_call_value(module: &SemModule, ty: &ResolvedTy) -> bool {
    is_initial_call_value(ty)
        || module.resources.contains_key(ty)
        || (matches!(
            ty,
            ResolvedTy::Named {
                head: hew_types::TypeHead::Nominal(_) | hew_types::TypeHead::Param(_),
                is_opaque: true,
                ..
            }
        ) && module.type_facts.get(ty).is_some_and(|row| {
            matches!(
                row.class,
                hew_types::ValueClass::BitCopy | hew_types::ValueClass::AffineHandle
            )
        }))
        || crate::stream_element(ty).is_some()
        || crate::sink_element(ty).is_some()
        || ty.is_builtin(hew_types::BuiltinType::ActorCall)
        || ty.is_builtin(hew_types::BuiltinType::Children)
        || ty.is_builtin(hew_types::BuiltinType::StartKeys)
        || module.actors.iter().any(|actor| actor.admits_target(ty))
        || module
            .supervisors
            .iter()
            .any(|supervisor| supervisor.handle_ty == *ty)
        || hew_types::runtime_call::collection_type_arguments(ty).is_some()
        || hew_types::runtime_call::shared_handle_payload(ty).is_some()
        || ty.is_encoding_value()
        || matches!(
            ty,
            ResolvedTy::GenericCallable { .. }
                | ResolvedTy::Function { .. }
                | ResolvedTy::Closure { .. }
                | ResolvedTy::TraitObject { .. }
        )
        || matches!(ty, ResolvedTy::Tuple(_))
        || module.aggregate_shape_for_type(ty).is_some()
        || module.variant_shape_for_type(ty).is_some()
}

fn is_supported_call_return(module: &SemModule, ty: &ResolvedTy) -> bool {
    matches!(ty, ResolvedTy::Unit | ResolvedTy::Never) || is_supported_call_value(module, ty)
}

/// Verify one consuming destructure: exact per-field recipes and result arity.
fn verify_destructure_shape(
    function: &SemFunction,
    operation: &SemOp,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    aggregate_shapes: &[SemAggregateShape],
    variant_shapes: &[SemVariantShape],
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let destructure = match &operation.kind {
        SemOpKind::Destructure { shape, aggregate } => types.get(&aggregate.value).map(|ty| {
            (
                "aggregate.destructure",
                ty,
                crate::aggregate_field_recipes(*shape, ty, aggregate_shapes, facts),
            )
        }),
        SemOpKind::VariantDestructure {
            shape,
            variant,
            source,
        } => types.get(&source.value).map(|ty| {
            (
                "variant.destructure",
                ty,
                crate::variant_field_recipes(*shape, *variant, ty, variant_shapes, facts),
            )
        }),
        _ => None,
    };
    let Some((operation_name, source_ty, recipes)) = destructure else {
        return;
    };
    let recipes = match recipes {
        Ok(recipes) => recipes,
        Err(reason) => {
            invalid_operation(function, operation.id, reason, diagnostics);
            return;
        }
    };
    if crate::OwnKind::of_ty(source_ty, facts).is_err() {
        invalid_operation(
            function,
            operation.id,
            format!(
                "{operation_name} operand `{}` has no exact ownership facts",
                source_ty.user_facing()
            ),
            diagnostics,
        );
    }
    if operation.results.len() != recipes.len() {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidResultArity {
                op: operation.id,
                actual: operation.results.len(),
            },
        ));
        return;
    }
    for (index, (result, recipe)) in operation.results.iter().zip(recipes).enumerate() {
        if result.ty != recipe.ty {
            invalid_operation(
                function,
                operation.id,
                format!(
                    "{operation_name} result {index} has `{}`, expected `{}`",
                    result.ty.user_facing(),
                    recipe.ty.user_facing()
                ),
                diagnostics,
            );
        }
    }
}

/// Inclusive value range a SIR integer type admits.
///
/// SIR is target-independent: `isize`/`usize` are bounded by their widest
/// (64-bit) domain here, and physical lowering applies the actual target
/// layout. Returns `None` for a non-integer type, whose separate arm already
/// rejects the operation.
fn sir_integer_range(ty: &ResolvedTy) -> Option<(i128, i128)> {
    match ty {
        ResolvedTy::I8 => Some((i128::from(i8::MIN), i128::from(i8::MAX))),
        ResolvedTy::I16 => Some((i128::from(i16::MIN), i128::from(i16::MAX))),
        ResolvedTy::I32 => Some((i128::from(i32::MIN), i128::from(i32::MAX))),
        ResolvedTy::I64 | ResolvedTy::Isize => Some((i128::from(i64::MIN), i128::from(i64::MAX))),
        ResolvedTy::U8 => Some((0, i128::from(u8::MAX))),
        ResolvedTy::U16 => Some((0, i128::from(u16::MAX))),
        ResolvedTy::U32 => Some((0, i128::from(u32::MAX))),
        ResolvedTy::U64 | ResolvedTy::Usize => Some((0, i128::from(u64::MAX))),
        _ => None,
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "the closed first-slice operation relation table is deliberately central so additions must make their verifier rule explicit"
)]
fn verify_operation_shape(
    function: &SemFunction,
    operation: &SemOp,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    aggregate_shapes: &[SemAggregateShape],
    variant_shapes: &[SemVariantShape],
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    if matches!(
        operation.kind,
        SemOpKind::Destructure { .. } | SemOpKind::VariantDestructure { .. }
    ) {
        verify_destructure_shape(
            function,
            operation,
            types,
            facts,
            aggregate_shapes,
            variant_shapes,
            diagnostics,
        );
        return;
    }
    if let SemOpKind::StreamPipe { capacity } = operation.kind {
        let element = match operation.results.as_slice() {
            [stream, sink] => crate::pipe_parts(&stream.ty, &sink.ty).filter(|_| {
                stream.own == crate::OwnKind::Owned && sink.own == crate::OwnKind::Owned
            }),
            _ => None,
        };
        if element.is_none() || capacity == 0 {
            invalid_operation(
                function,
                operation.id,
                "stream.pipe produces one owned Stream<T> and one owned Sink<T> of the same element"
                    .to_string(),
                diagnostics,
            );
        }
        return;
    }
    if matches!(operation.kind, SemOpKind::FinishLinearReceiver) {
        let valid = operation.results.is_empty()
            && function.terminal_receiver.is_some_and(|receiver| {
                function.params.first().is_some_and(|param| {
                    param.value == receiver
                        && param.own == OwnKind::Owned
                        && aggregate_shapes.iter().any(|shape| {
                            shape.aggregate_ty == param.ty
                                && shape.marker == hew_types::DeclarationMarker::Linear
                        })
                })
            });
        if !valid {
            invalid_operation(
                function,
                operation.id,
                "linear completion requires the checked owned terminal receiver and no results"
                    .into(),
                diagnostics,
            );
        }
        return;
    }
    let expected_results = usize::from(!matches!(
        operation.kind,
        SemOpKind::TaskScopeEnter { .. }
            | SemOpKind::TaskScopeClose { .. }
            | SemOpKind::RegisterDefer { .. }
            | SemOpKind::DestroyValue { .. }
            | SemOpKind::Abandon { .. }
            | SemOpKind::AllocPlace { .. }
            | SemOpKind::EndBorrow { .. }
            | SemOpKind::StoreInit { .. }
            | SemOpKind::StoreAssign { .. }
            | SemOpKind::EndLifetime { .. }
    ));
    if operation.results.len() != expected_results {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidResultArity {
                op: operation.id,
                actual: operation.results.len(),
            },
        ));
        return;
    }
    if let SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } = &operation.kind {
        if let Some(ty) = types.get(&value.value) {
            if crate::OwnKind::of_ty(ty, facts) != Ok(crate::OwnKind::Owned) {
                invalid_operation(
                    function,
                    operation.id,
                    format!("destroy_value operand `{}` is not owned", ty.user_facing()),
                    diagnostics,
                );
            }
        }
        return;
    }
    if let SemOpKind::TaskScopeEnter {
        duration: Some(duration),
        ..
    } = &operation.kind
    {
        if types.get(&duration.value) != Some(&ResolvedTy::Duration) {
            invalid_operation(
                function,
                operation.id,
                "scope deadline requires Duration".into(),
                diagnostics,
            );
        }
    }
    if matches!(
        operation.kind,
        SemOpKind::TaskScopeEnter { .. }
            | SemOpKind::TaskScopeClose { .. }
            | SemOpKind::RegisterDefer { .. }
            | SemOpKind::EndBorrow { .. }
    ) {
        // The lifetime relation requires an active local loan and proves
        // that every projection depending on it has already ended.
        return;
    }
    if expected_results == 0 {
        invalid_operation(
            function,
            operation.id,
            "operation is outside the verified SIR relation table".to_string(),
            diagnostics,
        );
        return;
    }
    let result = &operation.results[0];
    match &operation.kind {
        SemOpKind::TaskInvoke {
            args, signature, ..
        } => {
            let valid = result.ty == ResolvedTy::Task(Box::new(signature.return_ty.clone()))
                && args.len() == signature.params.len()
                && args
                    .iter()
                    .zip(&signature.params)
                    .all(|(argument, parameter)| {
                        types.get(&argument.operand.value) == Some(&parameter.ty)
                            && argument.decision
                                == match parameter.passing {
                                    crate::SemParamPassing::ReadOnly => {
                                        crate::BoundaryDecision::Copy
                                    }
                                    crate::SemParamPassing::Borrow => {
                                        crate::BoundaryDecision::Borrow
                                    }
                                    crate::SemParamPassing::BorrowMut => {
                                        crate::BoundaryDecision::BorrowMut
                                    }
                                    crate::SemParamPassing::Consume => {
                                        crate::BoundaryDecision::Move
                                    }
                                }
                    });
            if !valid {
                invalid_operation(
                    function,
                    operation.id,
                    "prepared task call disagrees with its checked signature".into(),
                    diagnostics,
                );
            }
        }
        SemOpKind::TaskSpawn { callable, .. } => {
            let valid = types.get(&callable.value).is_some_and(|ty| {
                crate::callable_parts(ty).is_ok_and(|(params, output, caps)| {
                    params.is_empty()
                        && caps.call == hew_types::CallableCallMode::Once
                        && result.ty == ResolvedTy::Task(Box::new(output.clone()))
                })
            });
            if !valid {
                invalid_operation(
                    function,
                    operation.id,
                    "task spawn requires a nullary once callable and its exact Task result".into(),
                    diagnostics,
                );
            }
        }
        SemOpKind::TaskScopeEnter { .. }
        | SemOpKind::TaskScopeClose { .. }
        | SemOpKind::RegisterDefer { .. } => unreachable!("result-free marker handled above"),
        SemOpKind::ConstUnit => {
            if result.ty != ResolvedTy::Unit || result.own != crate::OwnKind::None {
                invalid_operation(
                    function,
                    operation.id,
                    "const unit must produce exactly Unit without ownership".to_string(),
                    diagnostics,
                );
            }
        }
        SemOpKind::ConstInteger(_) if !result.ty.is_integer() => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "integer",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        // The exact mathematical value must be admitted by the result type.
        // SIR is target-independent, so `isize`/`usize` are checked against
        // their widest (64-bit) domain here; physical lowering applies the
        // actual target layout.
        SemOpKind::ConstInteger(value)
            if !sir_integer_range(&result.ty).is_some_and(|(lo, hi)| (lo..=hi).contains(value)) =>
        {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidConstType {
                    op: operation.id,
                    expected: "integer value in the result type's range",
                    actual: format!("{value} typed {}", result.ty.user_facing()),
                },
            ));
        }
        SemOpKind::ActorIngressAdapter(_) if result.ty != crate::static_address_type() => {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidConstType {
                    op: operation.id,
                    expected: "actor ingress callback pointer",
                    actual: result.ty.user_facing().to_string(),
                },
            ));
        }
        SemOpKind::ConstBool(_) if result.ty != ResolvedTy::Bool => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "bool",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        SemOpKind::ConstFloat(_) if !result.ty.is_float() => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "floating-point type",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        SemOpKind::ConstDuration(_) if result.ty != ResolvedTy::Duration => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "duration",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        SemOpKind::ConstChar(_) if result.ty != ResolvedTy::Char => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "char",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        SemOpKind::TupleMake { elements } => {
            let ResolvedTy::Tuple(element_tys) = &result.ty else {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.make result must have a semantic tuple type, found `{}`",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
                return;
            };
            if !is_initial_value_type(&result.ty) {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.make result `{}` is outside SIR's initial no-drop scalar/tuple value domain",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if element_tys.len() != elements.len() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.make for `{}` has {} operand(s), expected {}",
                        result.ty.user_facing(),
                        elements.len(),
                        element_tys.len()
                    ),
                    diagnostics,
                );
            }
            for (index, (element, expected_ty)) in elements.iter().zip(element_tys).enumerate() {
                if let Some(actual_ty) = types.get(&element.value) {
                    if actual_ty != expected_ty {
                        invalid_operation(
                            function,
                            operation.id,
                            format!(
                                "tuple.make operand {index} has `{}`, expected `{}`",
                                actual_ty.user_facing(),
                                expected_ty.user_facing()
                            ),
                            diagnostics,
                        );
                    }
                }
            }
        }
        SemOpKind::TupleGet { tuple, index } => {
            let Some(tuple_ty) = types.get(&tuple.value) else {
                return;
            };
            let ResolvedTy::Tuple(element_tys) = tuple_ty else {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.get operand has non-tuple semantic type `{}`",
                        tuple_ty.user_facing()
                    ),
                    diagnostics,
                );
                return;
            };
            if !is_initial_value_type(tuple_ty) {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.get operand `{}` is outside SIR's initial no-drop scalar/tuple value domain",
                        tuple_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            let Some(expected_ty) = usize::try_from(*index)
                .ok()
                .and_then(|index| element_tys.get(index))
            else {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.get index {index} is out of bounds for `{}` with {} element(s)",
                        tuple_ty.user_facing(),
                        element_tys.len()
                    ),
                    diagnostics,
                );
                return;
            };
            if &result.ty != expected_ty {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "tuple.get index {index} from `{}` produces `{}`, expected `{}`",
                        tuple_ty.user_facing(),
                        result.ty.user_facing(),
                        expected_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
        SemOpKind::ArrayMake { fields } => {
            let valid = matches!(&result.ty, ResolvedTy::Array(element, length)
                if usize::try_from(*length).ok() == Some(fields.len())
                    && fields.iter().all(|field| types.get(&field.value) == Some(element.as_ref())));
            if !valid {
                invalid_operation(
                    function,
                    operation.id,
                    "array.make elements disagree with its exact array type".into(),
                    diagnostics,
                );
            }
        }
        SemOpKind::ArrayRepeat { value } => {
            let valid = matches!(&result.ty, ResolvedTy::Array(element, length)
                if *length > 0 && types.get(&value.value) == Some(element.as_ref())
                    && (*length == 1 || facts.get(&hew_types::TypeInstanceKey((**element).clone())).is_some_and(|row| row.clone != hew_types::CloneKind::None)));
            if !valid {
                invalid_operation(function, operation.id, "array.repeat requires an exact nonempty array and a copyable seed when length exceeds one".into(), diagnostics);
            }
        }
        SemOpKind::AggregateMake { shape, fields } => {
            let recipes =
                match crate::aggregate_field_recipes(*shape, &result.ty, aggregate_shapes, facts) {
                    Ok(recipes) => recipes,
                    Err(reason) => {
                        invalid_operation(function, operation.id, reason, diagnostics);
                        return;
                    }
                };
            if crate::OwnKind::of_ty(&result.ty, facts).is_err() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "aggregate.make result `{}` has no exact ownership facts",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if fields.len() != recipes.len() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "aggregate.make for `{}` has {} field(s), expected {}",
                        result.ty.user_facing(),
                        fields.len(),
                        recipes.len()
                    ),
                    diagnostics,
                );
            }
            for (index, (field, recipe)) in fields.iter().zip(recipes).enumerate() {
                if !types
                    .get(&field.value)
                    .is_some_and(|ty| crate::call_boundary_types_match(ty, &recipe.ty))
                {
                    let actual = types
                        .get(&field.value)
                        .map_or("<undefined>".to_string(), |ty| ty.user_facing().to_string());
                    invalid_operation(
                        function,
                        operation.id,
                        format!(
                            "aggregate.make field {index} has `{actual}`, expected `{}`",
                            recipe.ty.user_facing()
                        ),
                        diagnostics,
                    );
                }
            }
        }
        SemOpKind::VariantMake {
            shape,
            variant,
            fields,
        } => {
            let recipes = match crate::variant_field_recipes(
                *shape,
                *variant,
                &result.ty,
                variant_shapes,
                facts,
            ) {
                Ok(recipes) => recipes,
                Err(reason) => {
                    invalid_operation(function, operation.id, reason, diagnostics);
                    return;
                }
            };
            if crate::OwnKind::of_ty(&result.ty, facts).is_err() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "variant.make result `{}` has no exact ownership facts",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if fields.len() != recipes.len() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "variant.make for `{}` variant {variant} has {} field(s), expected {}",
                        result.ty.user_facing(),
                        fields.len(),
                        recipes.len()
                    ),
                    diagnostics,
                );
            }
            for (index, (field, recipe)) in fields.iter().zip(recipes).enumerate() {
                if types.get(&field.value) != Some(&recipe.ty) {
                    let actual = types
                        .get(&field.value)
                        .map_or("<undefined>".to_string(), |ty| ty.user_facing().to_string());
                    invalid_operation(
                        function,
                        operation.id,
                        format!(
                            "variant.make field {index} has `{actual}`, expected `{}`",
                            recipe.ty.user_facing()
                        ),
                        diagnostics,
                    );
                }
            }
        }
        SemOpKind::AggregateProjectCopy {
            shape,
            aggregate,
            field,
        }
        | SemOpKind::AggregateProjectBorrow {
            shape,
            aggregate,
            field,
        } => {
            let borrowing = operation.kind.borrow_parent().is_some();
            let operation_name = if borrowing {
                "aggregate.project_borrow"
            } else {
                "aggregate.project_copy"
            };
            let Some(aggregate_ty) = types.get(&aggregate.value) else {
                return;
            };
            let recipes =
                match crate::aggregate_field_recipes(*shape, aggregate_ty, aggregate_shapes, facts)
                {
                    Ok(recipes) => recipes,
                    Err(reason) => {
                        invalid_operation(function, operation.id, reason, diagnostics);
                        return;
                    }
                };
            if crate::OwnKind::of_ty(aggregate_ty, facts).is_err() {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "{operation_name} operand `{}` has no exact ownership facts",
                        aggregate_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            let Some(recipe) = usize::try_from(*field)
                .ok()
                .and_then(|index| recipes.get(index))
            else {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "{operation_name} field {field} is out of bounds for `{}` with {} field(s)",
                        aggregate_ty.user_facing(),
                        recipes.len()
                    ),
                    diagnostics,
                );
                return;
            };
            if result.ty != recipe.ty {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "{operation_name} field {field} produces `{}`, expected `{}`",
                        result.ty.user_facing(),
                        recipe.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if !borrowing && recipe.clone == hew_types::CloneKind::None {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "aggregate.project_copy field {field} of `{}` has no copy operation",
                        aggregate_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
        SemOpKind::VariantIs {
            shape,
            variant,
            source,
        } => {
            let Some(source_ty) = types.get(&source.value) else {
                return;
            };
            if let Err(reason) =
                crate::variant_field_types(*shape, *variant, source_ty, variant_shapes)
            {
                invalid_operation(function, operation.id, reason, diagnostics);
            }
            if result.ty != ResolvedTy::Bool {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "variant.is produces `{}`, expected `bool`",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
        SemOpKind::VariantProjectCopy {
            shape,
            variant,
            source,
            field,
        }
        | SemOpKind::VariantProjectBorrow {
            shape,
            variant,
            source,
            field,
        } => {
            let borrowing = operation.kind.borrow_parent().is_some();
            let operation_name = if borrowing {
                "variant.project_borrow"
            } else {
                "variant.project_copy"
            };
            let Some(source_ty) = types.get(&source.value) else {
                return;
            };
            let recipes = match crate::variant_field_recipes(
                *shape,
                *variant,
                source_ty,
                variant_shapes,
                facts,
            ) {
                Ok(recipes) => recipes,
                Err(reason) => {
                    invalid_operation(function, operation.id, reason, diagnostics);
                    return;
                }
            };
            let Some(recipe) = usize::try_from(*field)
                .ok()
                .and_then(|index| recipes.get(index))
            else {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "{operation_name} field {field} is out of bounds for `{}` variant {variant} with {} field(s)",
                        source_ty.user_facing(),
                        recipes.len()
                    ),
                    diagnostics,
                );
                return;
            };
            if result.ty != recipe.ty {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "{operation_name} field {field} produces `{}`, expected `{}`",
                        result.ty.user_facing(),
                        recipe.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if borrowing && recipe.own != crate::OwnKind::Owned {
                invalid_operation(
                    function,
                    operation.id,
                    "variant.project_borrow requires an owning field; no-drop fields use an ordinary copy"
                        .to_string(),
                    diagnostics,
                );
            }
            if !borrowing && recipe.clone == hew_types::CloneKind::None {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "variant.project_copy field {field} of `{}` has no copy operation",
                        source_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
        SemOpKind::Cast { value, to } => {
            if &result.ty != to {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidCast {
                        op: operation.id,
                        reason: "operation result type differs from cast target type".to_string(),
                    },
                ));
            }
            if let Some(from) = types.get(&value.value) {
                if !from.can_lower_cast_to(to) {
                    diagnostics.push(diag(
                        function,
                        SirDiagnosticKind::InvalidCast {
                            op: operation.id,
                            reason: format!(
                                "checker does not admit `{}` as `{}`",
                                from.user_facing(),
                                to.user_facing()
                            ),
                        },
                    ));
                }
            }
        }
        SemOpKind::Unary { op, value } => {
            let Some(operand_ty) = types.get(&value.value) else {
                return;
            };
            let valid = match op {
                hew_parser::ast::UnaryOp::Not => {
                    operand_ty == &ResolvedTy::Bool && result.ty == ResolvedTy::Bool
                }
                hew_parser::ast::UnaryOp::Negate => {
                    operand_ty == &result.ty && operand_ty.is_float()
                }
                hew_parser::ast::UnaryOp::BitNot => {
                    operand_ty == &result.ty && operand_ty.is_integer()
                }
                // Raw dereference is rejected before HIR. A future safe load
                // operation will carry explicit memory semantics instead.
                hew_parser::ast::UnaryOp::RawDeref => false,
            };
            if !valid {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "unary `{op:?}` has invalid `{}` -> `{}` types",
                        operand_ty.user_facing(),
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
        SemOpKind::Binary { op, lhs, rhs } => {
            let (Some(lhs_ty), Some(rhs_ty)) = (types.get(&lhs.value), types.get(&rhs.value))
            else {
                return;
            };
            let valid = match op {
                hew_parser::ast::BinaryOp::And | hew_parser::ast::BinaryOp::Or => false,
                hew_parser::ast::BinaryOp::Equal | hew_parser::ast::BinaryOp::NotEqual => {
                    lhs_ty == rhs_ty
                        && result.ty == ResolvedTy::Bool
                        && (lhs_ty.is_numeric()
                            || matches!(
                                lhs_ty,
                                ResolvedTy::Bool
                                    | ResolvedTy::Char
                                    | ResolvedTy::Duration
                                    | ResolvedTy::Instant
                            ))
                }
                hew_parser::ast::BinaryOp::Less
                | hew_parser::ast::BinaryOp::LessEqual
                | hew_parser::ast::BinaryOp::Greater
                | hew_parser::ast::BinaryOp::GreaterEqual => {
                    lhs_ty == rhs_ty && result.ty == ResolvedTy::Bool
                }
                hew_parser::ast::BinaryOp::Range | hew_parser::ast::BinaryOp::RangeInclusive => {
                    lhs_ty == rhs_ty
                }
                hew_parser::ast::BinaryOp::Add
                | hew_parser::ast::BinaryOp::Subtract
                | hew_parser::ast::BinaryOp::Multiply
                | hew_parser::ast::BinaryOp::Divide
                | hew_parser::ast::BinaryOp::Modulo
                | hew_parser::ast::BinaryOp::Shl
                | hew_parser::ast::BinaryOp::Shr => {
                    lhs_ty == rhs_ty
                        && lhs_ty == &result.ty
                        && crate::checked_binary_failure_kinds(*op, lhs_ty).is_none()
                }
                hew_parser::ast::BinaryOp::BitAnd
                | hew_parser::ast::BinaryOp::BitOr
                | hew_parser::ast::BinaryOp::BitXor
                | hew_parser::ast::BinaryOp::WrappingAdd
                | hew_parser::ast::BinaryOp::WrappingSub
                | hew_parser::ast::BinaryOp::WrappingMul => {
                    lhs_ty == rhs_ty && lhs_ty == &result.ty
                }
            };
            if !valid {
                let reason = match op {
                    hew_parser::ast::BinaryOp::And | hew_parser::ast::BinaryOp::Or => {
                        "logical `&&` / `||` must be represented as SIR branch CFG, not Binary"
                            .to_string()
                    }
                    hew_parser::ast::BinaryOp::Add
                    | hew_parser::ast::BinaryOp::Subtract
                    | hew_parser::ast::BinaryOp::Multiply
                    | hew_parser::ast::BinaryOp::Divide
                    | hew_parser::ast::BinaryOp::Modulo
                    | hew_parser::ast::BinaryOp::Shl
                    | hew_parser::ast::BinaryOp::Shr
                        if lhs_ty.is_integer() =>
                    {
                        format!("checked integer `{op}` must use a CheckedBinary terminator")
                    }
                    hew_parser::ast::BinaryOp::Equal | hew_parser::ast::BinaryOp::NotEqual => {
                        "binary equality requires two scalar operands of the same type and a bool result"
                            .to_string()
                    }
                    _ => format!(
                        "binary `{op}` has incompatible `{}`, `{}` -> `{}` types",
                        lhs_ty.user_facing(),
                        rhs_ty.user_facing(),
                        result.ty.user_facing()
                    ),
                };
                invalid_operation(function, operation.id, reason, diagnostics);
            }
        }
        // A literal is an owned string, or the static address of its bytes
        // handed to a runtime operation.
        SemOpKind::ConstStr(_)
            if result.ty != ResolvedTy::String && result.ty != crate::static_address_type() =>
        {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidConstType {
                    op: operation.id,
                    expected: "string",
                    actual: result.ty.user_facing().to_string(),
                },
            ));
        }
        SemOpKind::ConstBytes(_) if result.ty != ResolvedTy::Bytes => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidConstType {
                op: operation.id,
                expected: "bytes",
                actual: result.ty.user_facing().to_string(),
            },
        )),
        SemOpKind::CopyValue { source }
        | SemOpKind::DynClone { source }
        | SemOpKind::Move { source } => {
            if let Some(source_ty) = types.get(&source.value) {
                if source_ty != &result.ty {
                    invalid_operation(
                        function,
                        operation.id,
                        format!(
                            "ownership operation has `{}` input and `{}` result",
                            source_ty.user_facing(),
                            result.ty.user_facing()
                        ),
                        diagnostics,
                    );
                }
            }
            if crate::OwnKind::of_ty(&result.ty, facts) != Ok(crate::OwnKind::Owned) {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "ownership operation result `{}` is not an owned value",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if matches!(operation.kind, SemOpKind::DynClone { .. })
                && !result.ty.is_shared_trait_object()
            {
                invalid_operation(
                    function,
                    operation.id,
                    format!(
                        "`dyn.clone` result `{}` is not a shared trait object",
                        result.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if matches!(operation.kind, SemOpKind::CopyValue { .. })
                && facts
                    .get(&result.ty)
                    .is_none_or(|row| row.clone == hew_types::CloneKind::None)
            {
                invalid_operation(
                    function,
                    operation.id,
                    format!("`{}` has no copy operation", result.ty.user_facing()),
                    diagnostics,
                );
            }
        }
        SemOpKind::BeginBorrow { owner } => {
            if !types.get(&owner.value).is_some_and(|source| {
                source == &result.ty
                    || crate::verify_callable_coercion(source, &result.ty, facts).is_ok()
            }) {
                invalid_operation(
                    function,
                    operation.id,
                    "begin_borrow must preserve its storage and callable argument contract"
                        .to_string(),
                    diagnostics,
                );
            }
        }
        SemOpKind::ConstInteger(_)
        | SemOpKind::ActorIngressAdapter(_)
        | SemOpKind::ConstBool(_)
        | SemOpKind::ConstFloat(_)
        | SemOpKind::ConstChar(_)
        | SemOpKind::ConstDuration(_)
        | SemOpKind::ConstStr(_)
        | SemOpKind::ConstBytes(_)
        | SemOpKind::FunctionMake { .. }
        | SemOpKind::ClosureMake { .. }
        | SemOpKind::GeneratorMake { .. }
        | SemOpKind::StreamPipe { .. }
        | SemOpKind::GeneratorCoerce { .. }
        | SemOpKind::CallableCoerce { .. }
        | SemOpKind::DynMake { .. } => {}
        // Dormant operations remain fail-closed until their producer and
        // complete semantic validation land together.
        SemOpKind::FinishLinearReceiver
        | SemOpKind::LoadBorrow { .. }
        | SemOpKind::EndBorrow { .. }
        | SemOpKind::DestroyValue { .. }
        | SemOpKind::Abandon { .. }
        | SemOpKind::Fork { .. }
        | SemOpKind::Destructure { .. }
        | SemOpKind::VariantDestructure { .. }
        | SemOpKind::AllocPlace { .. }
        | SemOpKind::LoadCopy { .. }
        | SemOpKind::LoadTake { .. }
        | SemOpKind::StoreInit { .. }
        | SemOpKind::StoreAssign { .. }
        | SemOpKind::EndLifetime { .. } => invalid_operation(
            function,
            operation.id,
            "operation is outside the verified SIR relation table".to_string(),
            diagnostics,
        ),
    }
}

/// A call to a `var self` method receives the receiver its failing callee
/// hands back, and passes exactly that value to its unwind block.
fn verify_call_handback(
    function: &SemFunction,
    id: OpId,
    callee: CallableId,
    unwind: &crate::CallUnwind,
    handback: Option<&crate::ValueDef>,
    callable_context: Option<&CallableContext<'_>>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let Some(context) = callable_context else {
        return;
    };
    let Some(target) = context.callable(callee) else {
        return;
    };
    let receiver = target
        .signature
        .params
        .first()
        .filter(|_| target.signature.hands_back_receiver());
    let carried = match unwind {
        crate::CallUnwind::Cleanup(edge) => edge.args.as_slice(),
        crate::CallUnwind::NotApplicable => &[],
    };
    let agrees = match (receiver, handback) {
        (None, None) => true,
        (Some(receiver), Some(handback)) => {
            handback.ty == receiver.ty
                && handback.own == receiver_handback_own(receiver)
                && matches!(carried, [only] if only.value == handback.id)
        }
        _ => false,
    };
    if !agrees {
        invalid_operation(
            function,
            id,
            format!(
                "direct call to `{}` must carry exactly the `var self` receiver its failing callee hands back",
                context.defs.path(target.declaration)
            ),
            diagnostics,
        );
    }
}

/// A consumed receiver comes back owned; a copied one owns nothing.
fn receiver_handback_own(receiver: &crate::SemAbiParam) -> OwnKind {
    if receiver.passing == SemParamPassing::Consume {
        OwnKind::Owned
    } else {
        OwnKind::None
    }
}

/// A `var self` receiver: the first parameter, consumed when it owns and
/// copied otherwise, and handed back to the caller in the second field of
/// the dual return. Its callee also hands it back when the call fails.
fn is_var_self_receiver(signature: &crate::SemSignature, parameter: usize) -> bool {
    parameter == 0
        && matches!(
            signature.params[0].passing,
            SemParamPassing::Consume | SemParamPassing::ReadOnly
        )
        && matches!(&signature.return_ty, ResolvedTy::Tuple(fields)
            if fields.len() == 2 && fields[1] == signature.params[0].ty)
}

#[allow(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "direct-call verification keeps callable ABI, result arity, and operand rules together at the SIR boundary"
)]
fn verify_direct_call_terminator(
    function: &SemFunction,
    id: OpId,
    callee: CallableId,
    args: &[crate::BoundaryOperand],
    result: &crate::CallResult,
    normal: Option<&crate::Edge>,
    types: &HashMap<ValueId, ResolvedTy>,
    callable_context: Option<&CallableContext<'_>>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let Some(callable_context) = callable_context else {
        // A context-free verifier cannot know whether a legal direct call is
        // unit-returning, but it can still enforce the initial 0-or-1 result
        // representation and the operand-use discipline above.
        return;
    };
    let Some(target) = callable_context.callable(callee) else {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::UnknownCallable { op: id, callee },
        ));
        return;
    };
    // An actor method is a direct callee only from a body of the same actor,
    // which lends its own state seat exclusively as the first argument.
    let admitted = match target.kind {
        SemCallableKind::HewDirect => true,
        SemCallableKind::HewClosure => false,
        SemCallableKind::HewActor(actor) => {
            callable_context
                .actors
                .get(actor.0 as usize)
                .is_some_and(|descriptor| {
                    descriptor.methods.contains(&callee)
                        && descriptor.bodies().any(|body| body == function.callable)
                })
                && args.first().is_some_and(|seat| {
                    seat.decision == crate::BoundaryDecision::BorrowMut
                        && function.params.first().map(|param| param.value)
                            == Some(seat.operand.value)
                })
        }
    };
    if target.call_conv != SemCallConv::Default || !admitted {
        invalid_operation(
            function,
            id,
            "direct call targets a callable outside SIR's default HewDirect ABI domain".to_string(),
            diagnostics,
        );
    }
    let never = target.signature.return_ty == ResolvedTy::Never;
    if normal.is_none() != never || matches!(result, crate::CallResult::Never) != never {
        invalid_operation(
            function,
            id,
            "direct call result and normal edge differ from its return type".to_string(),
            diagnostics,
        );
    }
    let expected_results = usize::from(!matches!(
        target.signature.return_ty,
        ResolvedTy::Unit | ResolvedTy::Never
    ));
    let actual_results = usize::from(matches!(result, crate::CallResult::Value(_)));
    if actual_results != expected_results {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidCallResultArity {
                op: id,
                callee,
                expected: expected_results,
                actual: actual_results,
            },
        ));
    } else if let crate::CallResult::Value(result) = result {
        if !crate::call_boundary_types_match(&result.ty, &target.signature.return_ty) {
            invalid_operation(
                function,
                id,
                format!(
                    "direct call result has `{}`, callee `{}` returns `{}`",
                    result.ty.user_facing(),
                    callable_context.defs.path(target.declaration),
                    target.signature.return_ty.user_facing()
                ),
                diagnostics,
            );
        }
    }
    if args.len() != target.signature.params.len() {
        invalid_operation(
            function,
            id,
            format!(
                "direct call to `{}` has {} argument(s), expected {}",
                callable_context.defs.path(target.declaration),
                args.len(),
                target.signature.params.len()
            ),
            diagnostics,
        );
    }
    for (index, (argument, parameter)) in args.iter().zip(&target.signature.params).enumerate() {
        let expected_decision = match parameter.passing {
            SemParamPassing::ReadOnly => crate::BoundaryDecision::Copy,
            SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
            SemParamPassing::BorrowMut => crate::BoundaryDecision::BorrowMut,
            SemParamPassing::Consume => crate::BoundaryDecision::Move,
        };
        if argument.decision != expected_decision {
            invalid_operation(
                function,
                id,
                format!(
                    "direct call argument {index} to `{}` is {:?}, expected {:?} for {:?} parameter passing",
                    callable_context.defs.path(target.declaration),
                    argument.decision,
                    expected_decision,
                    parameter.passing
                ),
                diagnostics,
            );
        }
        if let Some(actual) = types.get(&argument.operand.value) {
            if actual != &parameter.ty {
                invalid_operation(
                    function,
                    id,
                    format!(
                        "direct call argument {index} to `{}` has `{}`, expected `{}`",
                        callable_context.defs.path(target.declaration),
                        actual.user_facing(),
                        parameter.ty.user_facing()
                    ),
                    diagnostics,
                );
            }
        }
    }
}

/// Verify one extern call against the declaration it carries.
///
/// The declaration is the whole contract: argument types and boundary
/// decisions, and the result type and ownership. A C call has no fault ABI,
/// so an unwind edge is invalid.
#[expect(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "verify the complete extern terminator against its declaration and module context"
)]
fn verify_extern_call_terminator(
    function: &SemFunction,
    id: OpId,
    signature: &crate::ExternSignature,
    args: &[crate::BoundaryOperand],
    result: &crate::CallResult,
    normal: &crate::Edge,
    unwind: &crate::CallUnwind,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let symbol = &signature.symbol;
    if signature.failure_domain != hew_types::CallableFailureDomain::Abort {
        invalid_operation(
            function,
            id,
            "foreign calls cannot propagate Hew faults or host unwinds".into(),
            diagnostics,
        );
    }
    // The only cleanup edge is the budget charge of an owned result.
    let charges_result =
        matches!(result, crate::CallResult::Value(value) if value.own == OwnKind::Owned);
    if !matches!(unwind, crate::CallUnwind::NotApplicable) && !charges_result {
        invalid_operation(
            function,
            id,
            format!("extern `{symbol}` has no fault ABI and cannot carry an unwind edge"),
            diagnostics,
        );
    }
    if args.len() != signature.params.len() {
        invalid_operation(
            function,
            id,
            format!(
                "extern `{symbol}` declares {} parameters, called with {}",
                signature.params.len(),
                args.len()
            ),
            diagnostics,
        );
        return;
    }
    for (index, argument) in args.iter().enumerate() {
        let declared = &signature.params[index].ty;
        let Some(actual) = types.get(&argument.operand.value) else {
            continue;
        };
        if actual != declared {
            invalid_operation(
                function,
                id,
                format!(
                    "extern `{symbol}` argument {index} is `{}`, declared `{}`",
                    actual.user_facing(),
                    declared.user_facing()
                ),
                diagnostics,
            );
            continue;
        }
        let expected = match crate::OwnKind::of_ty(declared, facts) {
            Ok(own) => signature.param_decision(index, own),
            Err(reason) => {
                invalid_operation(function, id, reason, diagnostics);
                continue;
            }
        };
        if argument.decision != expected {
            invalid_operation(
                function,
                id,
                format!(
                    "extern `{symbol}` argument {index} has {:?} boundary, its declaration requires {expected:?}",
                    argument.decision
                ),
                diagnostics,
            );
        }
    }
    match result {
        crate::CallResult::Unit if signature.result == ResolvedTy::Unit => {
            if !normal.args.is_empty() {
                invalid_operation(
                    function,
                    id,
                    format!("unit extern `{symbol}` forwards a normal-edge value"),
                    diagnostics,
                );
            }
        }
        crate::CallResult::Value(value) if value.ty == signature.result => {
            match crate::OwnKind::of_ty(&signature.result, facts) {
                Ok(own) if own == value.own => {}
                Ok(own) => invalid_operation(
                    function,
                    id,
                    format!(
                        "extern `{symbol}` result is {:?}, its declared type requires {own:?}",
                        value.own
                    ),
                    diagnostics,
                ),
                Err(reason) => invalid_operation(function, id, reason, diagnostics),
            }
        }
        _ => invalid_operation(
            function,
            id,
            format!(
                "extern `{symbol}` result disagrees with its declared `{}`",
                signature.result.user_facing()
            ),
            diagnostics,
        ),
    }
}

#[allow(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "one closed runtime relation boundary checks arguments, result and failure CFG"
)]
fn verify_runtime_call_terminator(
    function: &SemFunction,
    id: OpId,
    family: hew_types::RuntimeCallFamily,
    args: &[crate::BoundaryOperand],
    result: &crate::CallResult,
    normal: &crate::Edge,
    unwind: &crate::CallUnwind,
    types: &HashMap<ValueId, ResolvedTy>,
    failure_paths: &mut FailurePaths<'_>,
    shapes: &VariantVerifyContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    use hew_types::{RuntimeArgumentEffect, RuntimeResultEffect};

    let Some(contract) = family.semantic_contract() else {
        invalid_operation(
            function,
            id,
            format!("runtime family `{family:?}` has no admitted semantic contract"),
            diagnostics,
        );
        return;
    };
    let parameter_types = args
        .iter()
        .map(|argument| types.get(&argument.operand.value).cloned())
        .collect::<Option<Vec<_>>>();
    let Some(parameter_types) = parameter_types else {
        return;
    };
    let result_ty = match result {
        crate::CallResult::Unit => ResolvedTy::Unit,
        crate::CallResult::Never => ResolvedTy::Never,
        crate::CallResult::Value(value) => value.ty.clone(),
    };
    let instantiated = match contract.instantiate(shapes.defs, &parameter_types, &result_ty) {
        Ok(contract) => contract,
        Err(reason) => {
            invalid_operation(function, id, reason, diagnostics);
            return;
        }
    };
    for (index, (argument, expected)) in args.iter().zip(contract.arguments).enumerate() {
        let Some(facts) = shapes.facts.get(&parameter_types[index]) else {
            continue;
        };
        let expected_decision = match expected.effect.resolve_operand(facts.class) {
            RuntimeArgumentEffect::Value => unreachable!("value ingress was resolved"),
            RuntimeArgumentEffect::Borrow => crate::BoundaryDecision::Borrow,
            RuntimeArgumentEffect::Copy => crate::BoundaryDecision::Copy,
            RuntimeArgumentEffect::Move => crate::BoundaryDecision::Move,
        };
        if argument.decision != expected_decision {
            invalid_operation(
                function,
                id,
                format!(
                    "runtime family `{family:?}` argument {index} has {:?} boundary, expected {expected_decision:?}",
                    argument.decision
                ),
                diagnostics,
            );
        }
    }

    let expected_own = match contract.result {
        RuntimeResultEffect::Unit | RuntimeResultEffect::Never => None,
        RuntimeResultEffect::BitCopy(_) => Some(crate::OwnKind::None),
        // A loan of a value argument zero still owns: no obligation of its own,
        // and no clone recipe required.
        RuntimeResultEffect::Borrowed(_) => {
            match crate::OwnKind::of_loan_result(&instantiated.result_ty, shapes.facts) {
                Ok(own) => Some(own),
                Err(reason) => {
                    invalid_operation(function, id, reason, diagnostics);
                    return;
                }
            }
        }
        RuntimeResultEffect::FreshOwned(_)
        | RuntimeResultEffect::UpdatedReceiver(_)
        | RuntimeResultEffect::FreshOwnedVariant(_)
        | RuntimeResultEffect::UpdatedReceiverAndValue(_) => Some(crate::OwnKind::Owned),
        RuntimeResultEffect::IndependentValue(_) => {
            if shapes
                .facts
                .get(&instantiated.result_ty)
                .is_some_and(|facts| facts.clone == hew_types::CloneKind::None)
            {
                invalid_operation(
                    function,
                    id,
                    "runtime read has no semantic copy for its result".into(),
                    diagnostics,
                );
                return;
            }
            match crate::OwnKind::of_ty(&instantiated.result_ty, shapes.facts) {
                Ok(own) => Some(own),
                Err(reason) => {
                    invalid_operation(function, id, reason, diagnostics);
                    return;
                }
            }
        }
    };
    match (expected_own, result) {
        (None, crate::CallResult::Never)
            if matches!(contract.result, RuntimeResultEffect::Never) =>
        {
            // The call never returns, so its mandatory normal edge is only
            // a structural continuation: the lifetime pass does not follow it.
            let unreachable_target = normal.args.is_empty()
                && failure_paths
                    .blocks
                    .get(&normal.target)
                    .is_some_and(|block| {
                        matches!(block.terminator, crate::SemTerminator::Unreachable)
                    });
            if !unreachable_target {
                invalid_operation(
                    function,
                    id,
                    format!(
                        "runtime family `{family:?}` never returns; its normal edge must be an argument-free unreachable block"
                    ),
                    diagnostics,
                );
            }
        }
        (None, crate::CallResult::Unit) if matches!(contract.result, RuntimeResultEffect::Unit) => {
            if !normal.args.is_empty() {
                invalid_operation(
                    function,
                    id,
                    "unit runtime call forwards a normal-edge value".to_string(),
                    diagnostics,
                );
            }
        }
        (Some(own), crate::CallResult::Value(value)) => {
            if value.ty != instantiated.result_ty || value.own != own {
                invalid_operation(
                    function,
                    id,
                    format!(
                        "runtime family `{family:?}` result is `{}`/{:?}, expected `{}`/{own:?}",
                        value.ty.user_facing(),
                        value.own,
                        instantiated.result_ty.user_facing()
                    ),
                    diagnostics,
                );
            }
            if let RuntimeResultEffect::FreshOwnedVariant(kind) = contract.result {
                if let Err(reason) = crate::runtime_variant_shape_refs(
                    shapes.defs,
                    kind,
                    &value.ty,
                    shapes.aggregate_shapes,
                    shapes.shapes,
                ) {
                    invalid_operation(function, id, reason, diagnostics);
                }
            }
            let forwarded = normal
                .args
                .iter()
                .filter(|operand| operand.value == value.id)
                .count();
            if forwarded != 1 {
                invalid_operation(
                    function,
                    id,
                    format!(
                        "runtime family `{family:?}` result must be forwarded exactly once on its normal edge, found {forwarded}"
                    ),
                    diagnostics,
                );
            }
        }
        _ => invalid_operation(
            function,
            id,
            format!("runtime family `{family:?}` result shape disagrees with its contract"),
            diagnostics,
        ),
    }

    match (contract.failures, unwind) {
        ([], crate::CallUnwind::NotApplicable) => {}
        (failures, crate::CallUnwind::Cleanup(edge))
            if !failures.is_empty() && (failures.len() == 1 || contract.propagates_fault()) =>
        {
            let expected = if contract.propagates_fault() {
                None
            } else {
                crate::runtime_failure_trap_kind(failures[0])
            };
            if !failure_paths.matches_exit(edge, expected) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: format!(
                            "runtime family `{family:?}` failure edge does not end only in {expected:?}"
                        ),
                    },
                ));
            }
        }
        _ => diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "runtime family `{family:?}` unwind shape disagrees with its exact failure set"
                ),
            },
        )),
    }
}

fn verify_value_call_terminator(
    function: &SemFunction,
    terminator: &SemTerminator,
    types: &HashMap<ValueId, ResolvedTy>,
    failure_paths: &mut FailurePaths<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let SemTerminator::ValueCall {
        id,
        ty,
        capability,
        args,
        result,
        unwind,
        ..
    } = terminator
    else {
        unreachable!("selected value call verifier requires a value call");
    };
    let (arity, result_ty) = match capability {
        hew_types::ValueCapability::Hash => (1, ResolvedTy::I64),
        _ => (2, ResolvedTy::Bool),
    };
    if args.len() != arity
        || args.iter().any(|arg| {
            arg.decision != crate::BoundaryDecision::Borrow
                || types.get(&arg.operand.value) != Some(ty)
        })
    {
        invalid_operation(
            function,
            *id,
            format!("selected {capability:?} requires {arity} borrowed operands of its exact type"),
            diagnostics,
        );
    }
    if !matches!(result, crate::CallResult::Value(value) if value.ty == result_ty && value.own == crate::OwnKind::None)
    {
        invalid_operation(
            function,
            *id,
            format!("selected {capability:?} requires its scalar {result_ty:?} result"),
            diagnostics,
        );
    }
    if !matches!(unwind, crate::CallUnwind::Cleanup(edge) if failure_paths.matches_exit(edge, None))
    {
        invalid_operation(
            function,
            *id,
            "selected value call requires cleanup that propagates the original fault".into(),
            diagnostics,
        );
    }
}

fn invalid_operation(
    function: &SemFunction,
    op: OpId,
    reason: String,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    diagnostics.push(diag(
        function,
        SirDiagnosticKind::InvalidOperation { op, reason },
    ));
}

#[allow(
    clippy::too_many_arguments,
    reason = "checked arithmetic keeps its type, result visibility and exact failure CFG contract together"
)]
fn verify_checked_binary_terminator(
    function: &SemFunction,
    id: OpId,
    op: hew_parser::ast::BinaryOp,
    lhs: &crate::Operand,
    rhs: &crate::Operand,
    result: &crate::ValueDef,
    normal: &crate::Edge,
    failures: &[crate::CheckedFailure],
    types: &HashMap<ValueId, ResolvedTy>,
    failure_paths: &mut FailurePaths<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let (Some(lhs_ty), Some(rhs_ty)) = (types.get(&lhs.value), types.get(&rhs.value)) else {
        return;
    };
    if !crate::checked_binary_types_match(op, lhs_ty, rhs_ty, &result.ty) {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "checked binary `{op}` has incompatible `{}`, `{}` -> `{}` types",
                    lhs_ty.user_facing(),
                    rhs_ty.user_facing(),
                    result.ty.user_facing()
                ),
            },
        ));
        return;
    }
    let Some(required) = crate::checked_binary_failure_kinds(op, &result.ty) else {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "binary `{op}` over `{}` is not checked integer arithmetic",
                    lhs_ty.user_facing()
                ),
            },
        ));
        return;
    };
    let actual: Vec<_> = failures.iter().map(|failure| failure.kind).collect();
    if actual != required {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "checked binary `{op}` has failure kinds {actual:?}, expected {required:?}"
                ),
            },
        ));
    }
    let forwarded = normal
        .args
        .iter()
        .filter(|operand| operand.value == result.id)
        .count();
    if forwarded != 1 {
        invalid_operation(
            function,
            id,
            format!(
                "checked binary result must be forwarded exactly once on its normal edge, found {forwarded}"
            ),
            diagnostics,
        );
    }
    for failure in failures {
        if !failure_paths.matches_exit(&failure.edge, Some(failure.kind)) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator {
                    reason: format!(
                        "checked binary `{op}` failure {:?} does not end only in a matching trap",
                        failure.kind
                    ),
                },
            ));
        }
    }
}

pub(crate) fn defer_drain_suffix(
    block: BlockId,
    blocks: &BTreeMap<BlockId, &crate::SemBlock>,
    visiting: &mut BTreeSet<BlockId>,
) -> bool {
    if !visiting.insert(block) {
        return false;
    }
    let Some(body) = blocks.get(&block) else {
        return false;
    };
    // Releases, and the infallible moves that return a `var self` receiver:
    // a failed call's handback rebuilt into the owners around its seat and
    // stored there, and a method's own receiver taken for its caller.
    if body.ops.iter().any(|op| {
        !matches!(
            op.kind,
            SemOpKind::EndBorrow { .. }
                | SemOpKind::DestroyValue { .. }
                | SemOpKind::EndLifetime { .. }
                | SemOpKind::AggregateMake { .. }
                | SemOpKind::StoreInit { .. }
                | SemOpKind::LoadTake { .. }
        )
    }) {
        return false;
    }
    let valid = match &body.terminator {
        SemTerminator::EnterDefer { .. }
        | SemTerminator::FinishDefer { .. }
        | SemTerminator::CleanupDispatch { .. }
        | SemTerminator::RecoverFault { .. } => true,
        // A failed mutable call returns its receiver through exactly the
        // slots it opened. Only their infallible continuation can drain.
        SemTerminator::RtCall {
            family,
            normal,
            unwind: crate::CallUnwind::NotApplicable,
            ..
        } if family.is_slot_refill() => defer_drain_suffix(normal.target, blocks, visiting),
        SemTerminator::Goto(edge) => defer_drain_suffix(edge.target, blocks, visiting),
        SemTerminator::Branch {
            then_target,
            else_target,
            ..
        } => {
            defer_drain_suffix(then_target.target, blocks, visiting)
                && defer_drain_suffix(else_target.target, blocks, visiting)
        }
        _ => false,
    };
    visiting.remove(&block);
    valid
}

fn interceptor_refusal_origin(
    function: &SemFunction,
    target: BlockId,
    context: Option<&CallableContext<'_>>,
    variants: &VariantVerifyContext<'_>,
) -> bool {
    let Some(context) = context else {
        return false;
    };
    let Some(callable) = context.by_id.get(&function.callable) else {
        return false;
    };
    if !matches!(
        callable.instance,
        CallableInstance::ActorInterceptEntry { .. }
    ) {
        return false;
    }
    let SemCallableKind::HewActor(actor) = callable.kind else {
        return false;
    };
    let Some(actor) = context.actors.get(actor.0 as usize) else {
        return false;
    };
    let outcome = ResolvedTy::Named {
        head: hew_types::KnownDecl::Outcome.head(),
        args: vec![actor.handle_ty.clone()],
        is_opaque: false,
    };
    let Some(fields) = hew_types::actor_protocol::interceptor_fields(context.defs, &outcome) else {
        return false;
    };
    let mut found = false;
    let valid = function.blocks.iter().all(|block| {
        let mut reaches = false;
        block
            .terminator
            .visit_successors_with_slots(|_, edge| reaches |= edge.target == target);
        if !reaches {
            return true;
        }
        found = true;
        let SemTerminator::SwitchVariant { shape, arms, .. } = &block.terminator else {
            return false;
        };
        let Some(shape) = variants.shapes.get(shape.0 as usize) else {
            return false;
        };
        fields
            .iter()
            .any(|(field, ty)| field == "response" && shape.enum_ty == *ty)
            && arms
                .iter()
                .filter(|arm| arm.target.target == target)
                .all(|arm| {
                    shape
                        .runtime_tags
                        .contains(&(crate::RuntimeVariantRole::OptionNone, arm.variant))
                })
    });
    found && valid
}

fn checked_raise_origin(
    target: BlockId,
    kind: crate::TrapKind,
    entry: BlockId,
    blocks: &BTreeMap<BlockId, &crate::SemBlock>,
    cfg: &crate::CfgIndex,
    visiting: &mut BTreeSet<BlockId>,
) -> bool {
    if target == entry || !visiting.insert(target) {
        return false;
    }
    // The CFG index names each incoming edge; scanning every block per raise
    // made verification quadratic in the number of checked operations.
    let predecessors = cfg.predecessors_of(target);
    for edge in predecessors {
        let Some(block) = blocks.get(&edge.source) else {
            return false;
        };
        let slot = edge.slot;
        let valid =
            match &block.terminator {
                SemTerminator::Materialize { .. } => {
                    slot.0 == 1 && kind == crate::TrapKind::HeapExceeded
                }
                SemTerminator::CheckedBinary { failures, .. } => {
                    slot.0 > 0
                        && failures
                            .get((slot.0 - 1) as usize)
                            .is_some_and(|failure| failure.kind == kind)
                }
                SemTerminator::RtCall {
                    family,
                    unwind: crate::CallUnwind::Cleanup(_),
                    ..
                } => {
                    slot.0 == 1
                        && family.semantic_contract().is_some_and(|contract| {
                            contract.failures.iter().all(|failure| {
                                crate::runtime_failure_trap_kind(*failure) == Some(kind)
                            }) && !contract.failures.is_empty()
                        })
                }
                SemTerminator::Goto(_) | SemTerminator::Branch { .. } => {
                    block.ops.iter().all(|op| {
                        matches!(
                            op.kind,
                            SemOpKind::EndBorrow { .. }
                                | SemOpKind::DestroyValue { .. }
                                | SemOpKind::EndLifetime { .. }
                        )
                    }) && checked_raise_origin(block.id, kind, entry, blocks, cfg, visiting)
                }
                _ => false,
            };
        if !valid {
            return false;
        }
    }
    visiting.remove(&target);
    !predecessors.is_empty()
}

/// Proofs are valid for this immutable function and this exact exit requirement.
struct FailurePaths<'a> {
    blocks: &'a BTreeMap<BlockId, &'a crate::SemBlock>,
    proofs: HashMap<(BlockId, Option<crate::TrapKind>), bool>,
}

impl<'a> FailurePaths<'a> {
    fn new(blocks: &'a BTreeMap<BlockId, &'a crate::SemBlock>) -> Self {
        Self {
            blocks,
            proofs: HashMap::default(),
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "the failure-path proof exhaustively checks cleanup terminators"
    )]
    fn matches_exit(&mut self, edge: &crate::Edge, expected: Option<crate::TrapKind>) -> bool {
        enum Step {
            Enter(BlockId),
            Finish(BlockId),
        }
        if let Some(known) = self.proofs.get(&(edge.target, expected)) {
            return *known;
        }
        let mut pending = vec![Step::Enter(edge.target)];
        while let Some(step) = pending.pop() {
            let id = match step {
                Step::Enter(id) => id,
                Step::Finish(id) => {
                    self.proofs.insert((id, expected), true);
                    continue;
                }
            };
            // An unfinished proof rejects a backedge. If any successor fails,
            // every unfinished ancestor reaches it and its false answer is final.
            // Siblings still queued for entry have no provisional answer.
            if let Some(&known) = self.proofs.get(&(id, expected)) {
                if known {
                    continue;
                }
                return false;
            }
            self.proofs.insert((id, expected), false);
            pending.push(Step::Finish(id));
            let Some(block) = self.blocks.get(&id) else {
                return false;
            };
            // Releases, the re-publication of a seat a call took and handed back
            // on this edge, the rebuilding of an owner opened around it, and the
            // moves and plain copies that hand a failing `var self` method's
            // receiver back. Nothing else runs on a failure edge.
            if block.ops.iter().any(|op| {
                !matches!(
                    op.kind,
                    SemOpKind::EndBorrow { .. }
                        | SemOpKind::TaskScopeClose { .. }
                        | SemOpKind::DestroyValue { .. }
                        | SemOpKind::EndLifetime { .. }
                        | SemOpKind::StoreInit { .. }
                        | SemOpKind::LoadTake { .. }
                        | SemOpKind::Destructure { .. }
                        | SemOpKind::AggregateMake { .. }
                ) && !crate::lifetime::is_plain_copy(op)
            }) {
                return false;
            }
            match &block.terminator {
                SemTerminator::Suspend {
                    kind:
                        crate::SuspendKind::Join {
                            mode: crate::TaskScopeJoinMode::PropagateFault,
                            ..
                        },
                    resumes,
                    cancel,
                    unwind,
                    ..
                } if expected.is_none() => {
                    pending.extend(
                        resumes
                            .iter()
                            .chain([cancel, unwind])
                            .rev()
                            .map(|edge| Step::Enter(edge.target)),
                    );
                }
                SemTerminator::EnterDefer { .. }
                | SemTerminator::FinishDefer { .. }
                | SemTerminator::RecoverFault { .. }
                | SemTerminator::ResumeUnwind { .. } => {
                    if expected.is_some() {
                        return false;
                    }
                }
                SemTerminator::CheckedRaiseFault { kind, .. } | SemTerminator::Trap { kind } => {
                    if expected != Some(*kind) {
                        return false;
                    }
                }
                SemTerminator::CleanupDispatch { fault, .. } => {
                    if expected.is_some() {
                        return false;
                    }
                    pending.push(Step::Enter(fault.target));
                }
                SemTerminator::Goto(next) => pending.push(Step::Enter(next.target)),
                SemTerminator::RtCall { family, normal, .. } if family.is_slot_refill() => {
                    pending.push(Step::Enter(normal.target));
                }
                SemTerminator::Branch {
                    then_target,
                    else_target,
                    ..
                } => {
                    pending.push(Step::Enter(else_target.target));
                    pending.push(Step::Enter(then_target.target));
                }
                SemTerminator::Return { .. }
                | SemTerminator::Panic { .. }
                | SemTerminator::Materialize { .. }
                | SemTerminator::CheckedBinary { .. }
                | SemTerminator::SwitchVariant { .. }
                | SemTerminator::Call { .. }
                | SemTerminator::WireCodec { .. }
                | SemTerminator::RtCall { .. }
                | SemTerminator::ExternCall { .. }
                | SemTerminator::ActorCall { .. }
                | SemTerminator::ValueCall { .. }
                | SemTerminator::IndirectCall { .. }
                | SemTerminator::DynCall { .. }
                | SemTerminator::Suspend { .. }
                | SemTerminator::Safepoint { .. }
                | SemTerminator::Unreachable => return false,
            }
        }
        true
    }
}

#[cfg(test)]
mod failure_path_tests;
mod slots;

struct VariantVerifyContext<'a> {
    defs: &'a hew_types::DefTable,
    facts: &'a TypeFactTable,
    aggregate_shapes: &'a [SemAggregateShape],
    shapes: &'a [SemVariantShape],
}

fn verify_variant_switch_terminator(
    function: &SemFunction,
    terminator: &SemTerminator,
    types: &HashMap<ValueId, ResolvedTy>,
    context: &VariantVerifyContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let SemTerminator::SwitchVariant {
        id,
        shape,
        scrutinee,
        arms,
    } = terminator
    else {
        unreachable!("variant-switch verifier requires a variant-switch terminator");
    };
    let Some(enum_ty) = types.get(&scrutinee.value) else {
        return;
    };
    let Some(descriptor) = usize::try_from(shape.0)
        .ok()
        .and_then(|index| context.shapes.get(index))
        .filter(|descriptor| descriptor.id == *shape)
    else {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!("variant shape {} is missing or non-canonical", shape.0),
            },
        ));
        return;
    };
    if !crate::call_boundary_types_match(&descriptor.enum_ty, enum_ty) {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "variant shape {} describes `{}`, not scrutinee `{}`",
                    shape.0,
                    descriptor.enum_ty.user_facing(),
                    enum_ty.user_facing()
                ),
            },
        ));
    }
    if crate::OwnKind::of_ty(enum_ty, context.facts).is_err() {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "variant switch scrutinee `{}` has no exact ownership facts",
                    enum_ty.user_facing()
                ),
            },
        ));
    }
    if arms.len() != descriptor.variants.len() {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "variant switch has {} arm(s), descriptor requires {}",
                    arms.len(),
                    descriptor.variants.len()
                ),
            },
        ));
    }
    let mut seen = HashSet::default();
    for arm in arms {
        if !seen.insert(arm.variant) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator {
                    reason: format!("variant switch repeats arm {}", arm.variant),
                },
            ));
        }
        verify_variant_switch_arm(function, *id, *shape, enum_ty, arm, context, diagnostics);
    }
    for variant in 0..descriptor.variants.len() {
        let variant = u32::try_from(variant).expect("verified variant count exceeds u32");
        if !seen.contains(&variant) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator {
                    reason: format!("variant switch is missing arm {variant}"),
                },
            ));
        }
    }
}

fn verify_variant_switch_arm(
    function: &SemFunction,
    id: OpId,
    shape: VariantShapeId,
    enum_ty: &ResolvedTy,
    arm: &crate::SemVariantArm,
    context: &VariantVerifyContext<'_>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    let recipes = match crate::variant_field_recipes(
        shape,
        arm.variant,
        enum_ty,
        context.shapes,
        context.facts,
    ) {
        Ok(recipes) => recipes,
        Err(reason) => {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator { reason },
            ));
            return;
        }
    };
    if arm.fields.len() != recipes.len() {
        diagnostics.push(diag(
            function,
            SirDiagnosticKind::InvalidTerminator {
                reason: format!(
                    "variant arm {} defines {} field(s), descriptor requires {}",
                    arm.variant,
                    arm.fields.len(),
                    recipes.len()
                ),
            },
        ));
    }
    for (index, (field, recipe)) in arm.fields.iter().zip(&recipes).enumerate() {
        if field.ty != recipe.ty {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::InvalidTerminator {
                    reason: format!(
                        "variant arm {} field {index} has `{}`, expected `{}`",
                        arm.variant,
                        field.ty.user_facing(),
                        recipe.ty.user_facing()
                    ),
                },
            ));
        }
    }
    if arm.target.args.len() != arm.fields.len()
        || arm
            .target
            .args
            .iter()
            .zip(&arm.fields)
            .any(|(argument, field)| argument.value != field.id)
    {
        invalid_operation(
            function,
            id,
            format!(
                "variant arm {} must forward every defined field exactly once and in declaration order",
                arm.variant
            ),
            diagnostics,
        );
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "the verifier keeps the closed terminator dispatch visibly exhaustive"
)]
#[allow(
    clippy::too_many_arguments,
    reason = "one exhaustive terminator match reading the body's shared verification context"
)]
fn verify_terminator_shape(
    function: &SemFunction,
    block: &crate::SemBlock,
    types: &HashMap<ValueId, ResolvedTy>,
    failure_paths: &mut FailurePaths<'_>,
    cfg: &crate::CfgIndex,
    callable_context: Option<&CallableContext<'_>>,
    variants: &VariantVerifyContext<'_>,
    cleanup_suffixes: &BTreeMap<BlockId, usize>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    // A direct variant constructs outside a checked boundary because it boxes
    // nothing; an owned indirect variant allocates and must stay checked.
    for op in &block.ops {
        if matches!(op.kind, SemOpKind::VariantMake { .. })
            && op
                .results
                .first()
                .is_some_and(|result| result.own == OwnKind::Owned)
            && op.kind.is_managed_materialization(variants.shapes)
        {
            invalid_operation(
                function,
                op.id,
                "an owned indirect variant must be built by its checked materialization".into(),
                diagnostics,
            );
        }
    }
    let terminator = &block.terminator;
    match terminator {
        SemTerminator::Materialize {
            operation, failure, ..
        } => {
            if !operation.kind.is_managed_materialization(variants.shapes)
                || operation.results.len() != 1
                || !failure_paths.matches_exit(failure, Some(crate::TrapKind::HeapExceeded))
            {
                invalid_operation(
                    function,
                    operation.id,
                    "managed acquisition requires one result and HeapExceeded cleanup".into(),
                    diagnostics,
                );
            }
        }
        SemTerminator::Safepoint {
            cancel: Some(cancel),
            ..
        } => {
            if !failure_paths.matches_exit(cancel, None) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "safepoint cancellation must leave through fault cleanup".into(),
                    },
                ));
            }
        }
        SemTerminator::RecoverFault {
            result,
            deadline_variant,
            fault_variant,
            unwind,
            ..
        } => {
            let valid = result.own == OwnKind::Owned
                && variants.shapes.iter().any(|shape| {
                    shape.enum_ty == result.ty
                        && !shape.is_indirect
                        && shape.variants.len() == 2
                        && [(*deadline_variant, "Deadline"), (*fault_variant, "Fault")]
                            .iter()
                            .all(|(tag, name)| {
                                shape.variants.get(*tag as usize).is_some_and(|variant| {
                                    variant.name == *name
                                        && variant.fields.len() == 1
                                        && variant.fields[0].ty == ResolvedTy::String
                                })
                            })
                });
            if !valid || !failure_paths.matches_exit(unwind, None) {
                diagnostics.push(diag(function, SirDiagnosticKind::InvalidTerminator { reason: "scope recovery requires owned Deadline/Fault string variants and a propagating cancellation edge".into() }));
            }
        }

        SemTerminator::ActorCall {
            id,
            operation,
            args,
            result,
            unwind,
            ..
        } => {
            let check = (|| {
                let context =
                    callable_context.ok_or("actor boundary requires its module contracts")?;
                let signature = operation.signature(
                    context.defs,
                    context.actors,
                    context.supervisors,
                    |id| {
                        context
                            .callable(id)
                            .map(|callable| (&callable.instance, callable.signature.clone()))
                    },
                )?;
                if args.len() != signature.params.len()
                    || args.iter().zip(&signature.params).any(|(arg, param)| {
                        arg.decision
                            != match param.passing {
                                crate::SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
                                _ => crate::BoundaryDecision::Move,
                            }
                            || types.get(&arg.operand.value) != Some(&param.ty)
                    })
                {
                    return Err(
                        "actor boundary must transfer its complete typed payload".to_string()
                    );
                }
                match result {
                    crate::CallResult::Unit if signature.return_ty == ResolvedTy::Unit => {}
                    crate::CallResult::Value(value)
                        if value.ty == signature.return_ty
                            && value.own == OwnKind::of_ty(&value.ty, variants.facts)? => {}
                    _ => return Err("actor boundary result differs from its protocol".into()),
                }
                if !matches!(unwind, crate::CallUnwind::Cleanup(edge) if failure_paths.matches_exit(edge, None))
                {
                    return Err("actor boundary requires cleanup that propagates its fault".into());
                }
                Ok(())
            })();
            if let Err(reason) = check {
                invalid_operation(function, *id, reason, diagnostics);
            }
        }
        SemTerminator::FinishDefer { next, .. } => {
            if !defer_drain_suffix(next.target, failure_paths.blocks, &mut BTreeSet::new()) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason:
                            "defer finish must advance through finite cleanup to the next boundary"
                                .into(),
                    },
                ));
            }
        }
        SemTerminator::CleanupDispatch { fault, .. } => {
            if !failure_paths.matches_exit(fault, None) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "cleanup dispatch fault edge must continue bounded fault cleanup"
                            .into(),
                    },
                ));
            }
        }
        SemTerminator::CheckedRaiseFault { kind, cleanup } => {
            let refused_entry = *kind == crate::TrapKind::ActorRefused
                && interceptor_refusal_origin(function, block.id, callable_context, variants);
            if !refused_entry
                && !checked_raise_origin(
                    block.id,
                    *kind,
                    function.entry,
                    failure_paths.blocks,
                    cfg,
                    &mut BTreeSet::new(),
                )
            {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "checked raise does not match its producing failure edge".into(),
                    },
                ));
            }
            if !failure_paths.matches_exit(cleanup, None) {
                diagnostics.push(diag(function, SirDiagnosticKind::InvalidTerminator { reason: "checked raise requires bounded cleanup preserving its materialized fault".into() }));
            }
        }
        SemTerminator::Return { value: Some(value) } if function.return_ty == ResolvedTy::Unit => {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::UnitReturnValue {
                    value: value.operand.value,
                },
            ));
        }
        SemTerminator::Return { value: Some(value) } => {
            if let Some(actual) = types.get(&value.operand.value) {
                if actual != &function.return_ty {
                    diagnostics.push(diag(
                        function,
                        SirDiagnosticKind::ReturnType {
                            expected: function.return_ty.user_facing().to_string(),
                            actual: Some(actual.user_facing().to_string()),
                        },
                    ));
                }
            }
        }
        SemTerminator::Return { value: None } if function.return_ty != ResolvedTy::Unit => {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::ReturnType {
                    expected: function.return_ty.user_facing().to_string(),
                    actual: None,
                },
            ));
        }
        SemTerminator::Branch { condition, .. } => {
            if let Some(actual) = types.get(&condition.value) {
                if actual != &ResolvedTy::Bool {
                    diagnostics.push(diag(
                        function,
                        SirDiagnosticKind::BranchConditionType {
                            value: condition.value,
                            actual: actual.user_facing().to_string(),
                        },
                    ));
                }
            }
        }
        switch @ SemTerminator::SwitchVariant { .. } => {
            verify_variant_switch_terminator(function, switch, types, variants, diagnostics);
        }
        SemTerminator::Call {
            id,
            callee,
            args,
            result,
            normal,
            unwind,
            handback,
        } => {
            verify_direct_call_terminator(
                function,
                *id,
                *callee,
                args,
                result,
                normal.as_ref(),
                types,
                callable_context,
                diagnostics,
            );
            verify_call_handback(
                function,
                *id,
                *callee,
                unwind,
                handback.as_ref(),
                callable_context,
                diagnostics,
            );
        }
        SemTerminator::CheckedBinary {
            id,
            op,
            lhs,
            rhs,
            result,
            normal,
            failures,
        } => verify_checked_binary_terminator(
            function,
            *id,
            *op,
            lhs,
            rhs,
            result,
            normal,
            failures,
            types,
            failure_paths,
            diagnostics,
        ),
        call @ SemTerminator::IndirectCall { id, .. } => {
            if let Err(reason) = verify_indirect_call(
                function,
                call,
                types,
                variants.facts,
                failure_paths,
                callable_context,
            ) {
                invalid_operation(function, *id, reason, diagnostics);
            }
        }
        call @ SemTerminator::DynCall { id, .. } => {
            if let Err(reason) =
                verify_dyn_call(call, types, variants.facts, failure_paths, callable_context)
            {
                invalid_operation(function, *id, reason, diagnostics);
            }
        }
        call @ SemTerminator::ValueCall { .. } => {
            verify_value_call_terminator(function, call, types, failure_paths, diagnostics);
        }
        SemTerminator::Panic {
            message,
            assertion,
            cleanup,
        } => {
            if types.get(&message.operand.value) != Some(&ResolvedTy::String)
                || message.decision != crate::BoundaryDecision::Borrow
            {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "panic requires one borrowed String message".into(),
                    },
                ));
            }
            if assertion.as_ref().is_some_and(|values| {
                values.iter().any(|value| {
                    types.get(&value.operand.value) != Some(&ResolvedTy::String)
                        || value.decision != crate::BoundaryDecision::Borrow
                })
            }) {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "assertion payload requires three borrowed String operands".into(),
                    },
                ));
            }
            if !failure_paths.matches_exit(cleanup, None)
                || cleanup_suffixes.get(&cleanup.target) != Some(&0)
            {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: "panic requires finite cleanup that propagates its original fault"
                            .into(),
                    },
                ));
            }
        }
        SemTerminator::ExternCall {
            id,
            signature,
            args,
            result,
            normal,
            unwind,
        } => verify_extern_call_terminator(
            function,
            *id,
            signature,
            args,
            result,
            normal,
            unwind,
            types,
            variants.facts,
            diagnostics,
        ),
        SemTerminator::WireCodec {
            id,
            codec,
            plan,
            decode_result,
            args,
            result,
            normal,
            unwind,
        } => {
            if plan.property_input != (codec.direction == hew_types::CodecDirection::TestInput) {
                invalid_operation(
                    function,
                    *id,
                    "codec input purpose differs from its typed plan".into(),
                    diagnostics,
                );
            }
            if let Err(reason) = plan.verify(variants.aggregate_shapes, variants.shapes) {
                invalid_operation(function, *id, reason, diagnostics);
            }
            let valid_input = args.first().is_some_and(|arg| {
                types
                    .get(&arg.operand.value)
                    .is_some_and(|ty| codec.accepts_input(&plan.root, ty))
            }) && args
                .iter()
                .all(|arg| arg.decision == crate::BoundaryDecision::Borrow)
                && if matches!(codec.direction, hew_types::CodecDirection::MetaSet(_)) {
                    args.len() == 2 && types.get(&args[1].operand.value) == Some(&ResolvedTy::Bytes)
                } else {
                    args.len() == 1
                };
            let valid_result = match result {
                crate::CallResult::Value(value) => {
                    let ty_matches = codec.accepts_output(&plan.root, &value.ty);
                    ty_matches && normal.args.iter().any(|arg| arg.value == value.id)
                }
                _ => false,
            };
            let text_cases_valid = match (decode_result, result) {
                (Some(cases), crate::CallResult::Value(value))
                    if codec.direction == hew_types::CodecDirection::Decode =>
                {
                    variants
                        .shapes
                        .get(cases.shape.0 as usize)
                        .is_some_and(|shape| {
                            shape.enum_ty == value.ty
                                && cases.ok != cases.error
                                && shape.variants.len() == 2
                                && shape.variants.get(cases.ok as usize).is_some_and(|case| {
                                    case.fields.len() == 1 && case.fields[0].ty == plan.root
                                })
                                && shape
                                    .variants
                                    .get(cases.error as usize)
                                    .is_some_and(|case| {
                                        case.fields.len() == 1
                                            && case.fields[0].ty == cases.error_ty
                                            && plan.plans.contains_key(&cases.error_ty)
                                    })
                        })
                }
                (None, _) => codec.direction != hew_types::CodecDirection::Decode,
                _ => false,
            };
            if !valid_input
                || !valid_result
                || !text_cases_valid
                || !matches!(unwind, crate::CallUnwind::Cleanup(edge) if failure_paths.matches_exit(edge, None))
            {
                invalid_operation(function, *id, "wire codec requires its exact borrowed input, complete result and fault cleanup".into(), diagnostics);
            }
        }
        SemTerminator::RtCall {
            id,
            family,
            args,
            result,
            normal,
            unwind,
        } => verify_runtime_call_terminator(
            function,
            *id,
            *family,
            args,
            result,
            normal,
            unwind,
            types,
            failure_paths,
            variants,
            diagnostics,
        ),
        SemTerminator::ResumeUnwind { handback } => {
            // A `var self` method hands its receiver back on every fault exit;
            // no other body hands anything back.
            let receiver = callable_context
                .and_then(|context| context.callable(function.callable))
                .filter(|callable| callable.signature.hands_back_receiver())
                .and_then(|callable| callable.signature.params.first());
            let agrees = match (receiver, handback) {
                (None, None) => true,
                (Some(receiver), Some(handback)) => {
                    handback.decision
                        == if receiver_handback_own(receiver) == OwnKind::Owned {
                            crate::BoundaryDecision::Move
                        } else {
                            crate::BoundaryDecision::Copy
                        }
                        && types.get(&handback.operand.value) == Some(&receiver.ty)
                }
                _ => false,
            };
            if !agrees {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason:
                            "a fault exit hands back exactly the `var self` receiver of its method"
                                .into(),
                    },
                ));
            }
        }
        SemTerminator::Safepoint { cancel: None, .. }
        | SemTerminator::EnterDefer { .. }
        | SemTerminator::Return { .. }
        | SemTerminator::Goto(_)
        | SemTerminator::Trap { .. }
        | SemTerminator::Unreachable => {}
        // `Trap`'s kind table and `Suspend`'s shape rules - §1.5's kind/arity/
        // mode agreement and the cancel-edge and resume-edge orderings -
        // belong to the phase that emits one, and neither has a producer on
        // this route. An unverified terminator is refused for the same reason
        // an unverified operation is: admitting it would let a shape nothing
        // checks reach MIR. This is the operation arm's refusal, not a new
        // ownership rule.
        SemTerminator::Suspend {
            kind,
            inputs,
            result,
            resumes,
            ..
        } => {
            let valid = match kind {
                crate::SuspendKind::Ask {
                    actor,
                    message,
                    sealed,
                    policy,
                } => {
                    callable_context
                        .and_then(|context| {
                            Some((context.defs, context.actors.get(actor.0 as usize)?))
                        })
                        .filter(|(_, descriptor)| descriptor.id == *actor)
                        .and_then(|(defs, descriptor)| {
                            let target = types.get(&inputs.first()?.operand.value)?;
                            // The sealed message inside `ActorError` is a
                            // per-call-site fact; the protocol owns the reply
                            // and the request, which is what this verifies.
                            let crate::CallResult::Value(value) = result else {
                                return None;
                            };
                            let metadata = matches!(inputs.as_slice(), [_, .., last]
                                if last.decision == crate::BoundaryDecision::Borrow);
                            descriptor
                                .ask_signature(defs, &crate::ActorCallProtocol {
                                    actor: *actor,
                                    message: *message,
                                    target: target.clone(),
                                    result: value.ty.clone(),
                                    policy: *policy,
                                    sealed: *sealed,
                                    metadata,
                                })
                                .ok()
                        })
                        .is_some_and(|signature| {
                            resumes.len() == 1
                                && inputs.len() == signature.params.len()
                                // The target is read to address the actor and
                                // is retained nowhere past the reply, so it is
                                // borrowed; every request argument transfers.
                                && inputs.iter().zip(&signature.params).enumerate().all(
                                    |(index, (input, parameter))| {
                                        let expected = if index == 0 || parameter.passing == crate::SemParamPassing::Borrow {
                                            crate::BoundaryDecision::Borrow
                                        } else {
                                            crate::BoundaryDecision::Move
                                        };
                                        input.decision == expected
                                            && types.get(&input.operand.value) == Some(&parameter.ty)
                                    },
                                )
                                && matches!(result, crate::CallResult::Value(value) if value.ty == signature.return_ty)
                        })
                }
                crate::SuspendKind::ServiceAcquire { actor, operation } => {
                    use hew_types::runtime_call::ServiceOp;
                    let export = *operation == ServiceOp::Export;
                    let admitted = |descriptor: &crate::SemActor| match operation {
                        ServiceOp::Lookup => true,
                        ServiceOp::Receive | ServiceOp::Export => descriptor.admits_service(export),
                        _ => false,
                    };
                    callable_context.and_then(|context| context.actors.get(actor.0 as usize)).is_some_and(|descriptor| {
                        let argument_types = inputs.iter().map(|input| types.get(&input.operand.value).cloned()).collect::<Option<Vec<_>>>();
                        resumes.len() == 1
                            && descriptor.id == *actor
                            && admitted(descriptor)
                            && inputs.iter().all(|input| input.decision == crate::BoundaryDecision::Borrow)
                            && matches!(result, crate::CallResult::Value(value)
                                if argument_types.is_some_and(|arguments| {
                                    operation.row().contract.expect("service contract").matches_signature(variants.defs, &arguments, &value.ty)
                                        && matches!(&value.ty, ResolvedTy::Named { args, .. }
                                            if if export {
                                                matches!(args.first(), Some(ResolvedTy::Named { args, .. }) if args.as_slice() == [descriptor.handle_ty.clone()])
                                            } else {
                                                args.first() == Some(&descriptor.handle_ty)
                                            })
                                        && (!export || arguments.get(1) == Some(&descriptor.handle_ty))
                                }) && OwnKind::of_ty(&value.ty, variants.facts) == Ok(value.own))
                    })
                }
                crate::SuspendKind::SemaphoreAcquire { operation } => {
                    let argument_types = inputs
                        .iter()
                        .map(|input| types.get(&input.operand.value).cloned())
                        .collect::<Option<Vec<_>>>();
                    resumes.len() == 1
                        && inputs
                            .iter()
                            .all(|input| input.decision == crate::BoundaryDecision::Borrow)
                        && matches!(result, crate::CallResult::Value(value)
                            if argument_types.is_some_and(|arguments| operation.contract().matches_signature(variants.defs, &arguments, &value.ty))
                                && OwnKind::of_ty(&value.ty, variants.facts) == Ok(value.own))
                }
                crate::SuspendKind::NativeIo { operation } => {
                    let argument_types = inputs
                        .iter()
                        .map(|input| types.get(&input.operand.value).cloned())
                        .collect::<Option<Vec<_>>>();
                    resumes.len() == 1
                        && inputs
                            .iter()
                            .all(|input| input.decision == crate::BoundaryDecision::Borrow)
                        && matches!(result, crate::CallResult::Value(value)
                            if argument_types.is_some_and(|arguments| operation.contract().matches_signature(variants.defs, &arguments, &value.ty))
                                && OwnKind::of_ty(&value.ty, variants.facts) == Ok(value.own))
                }
                // The job owns every input: a copy for a plain value, a moved
                // owner otherwise. Submission wraps even a unit result.
                crate::SuspendKind::Offload { function } => callable_context
                    .and_then(|context| context.offloads.get(usize::try_from(function.0).ok()?))
                    .is_some_and(|signature| {
                        use hew_types::extern_table::OffloadKind;
                        let Some(job) = &signature.offload else { return false };
                        if matches!(job, OffloadKind::BlockingOn { parameter, .. } if *parameter >= inputs.len()) {
                            return false;
                        }
                        let owns = |ty: &ResolvedTy| OwnKind::of_ty(ty, variants.facts);
                        signature.failure_domain == hew_types::CallableFailureDomain::Abort
                            && resumes.len() == 1
                            && inputs.len() == signature.params.len()
                            && inputs.iter().zip(&signature.params).enumerate().all(|(index, (input, parameter))| {
                                if types.get(&input.operand.value) != Some(&parameter.ty) {
                                    return false;
                                }
                                if job.borrows(index) {
                                    return input.decision == crate::BoundaryDecision::BorrowMut
                                        && matches!(parameter.ty, ResolvedTy::Named { is_opaque: true, .. });
                                }
                                match owns(&parameter.ty) {
                                    Ok(OwnKind::Owned) => input.decision == crate::BoundaryDecision::Move,
                                    Ok(OwnKind::None) => input.decision == crate::BoundaryDecision::Copy,
                                    _ => false,
                                }
                            })
                            && matches!(result, crate::CallResult::Value(value)
                                if value.ty == crate::offload_result(&signature.result) && owns(&value.ty) == Ok(value.own))
                    }),
                crate::SuspendKind::Sleep => {
                    resumes.len() == 1
                        && matches!(result, crate::CallResult::Unit)
                        && matches!(inputs.as_slice(), [input]
                        if input.decision == crate::BoundaryDecision::Copy
                        && types.get(&input.operand.value) == Some(&ResolvedTy::Duration))
                }
                // A deadline, not a span.
                crate::SuspendKind::SleepUntil => {
                    resumes.len() == 1
                        && matches!(result, crate::CallResult::Unit)
                        && matches!(inputs.as_slice(), [input]
                        if input.decision == crate::BoundaryDecision::Copy
                        && types.get(&input.operand.value) == Some(&ResolvedTy::Instant))
                }
                crate::SuspendKind::Await => {
                    resumes.len() == usize::from(!matches!(result, crate::CallResult::Never))
                        && matches!(inputs.as_slice(), [input]
                        if input.decision == crate::BoundaryDecision::Move
                        && matches!(types.get(&input.operand.value), Some(ResolvedTy::Task(output))
                            if match result {
                                crate::CallResult::Unit => **output == ResolvedTy::Unit,
                                crate::CallResult::Never => **output == ResolvedTy::Never,
                                crate::CallResult::Value(value) => value.ty == **output
                                    && value.ty != ResolvedTy::Never,
                            }))
                }
                crate::SuspendKind::Yield => {
                    let yielded = callable_context
                        .and_then(|context| {
                            context.closures.iter().find(|closure| {
                                closure
                                    .entries
                                    .iter()
                                    .any(|entry| entry.body == function.callable)
                            })
                        })
                        .and_then(|closure| closure.generator_yield());
                    resumes.len() == 1
                        && matches!(result, crate::CallResult::Unit)
                        && matches!(inputs.as_slice(), [input]
                            if input.decision == crate::BoundaryDecision::Move
                            && types.get(&input.operand.value) == yielded)
                        && yielded.is_some()
                }
                crate::SuspendKind::GeneratorNext { .. } => {
                    resumes.len() == 1
                        && matches!(inputs.as_slice(), [input]
                        if input.decision == crate::BoundaryDecision::BorrowMut
                        && types.get(&input.operand.value).and_then(crate::generator_parts)
                            .is_some_and(|(yielded, _)| matches!(result, crate::CallResult::Value(value)
                                if value.ty == ResolvedTy::named_builtin(hew_types::BuiltinType::Option, vec![yielded.clone()]))))
                }
                crate::SuspendKind::StreamNext { .. } => {
                    resumes.len() == 1
                        && matches!(inputs.as_slice(), [input]
                        if input.decision == crate::BoundaryDecision::BorrowMut
                        && types.get(&input.operand.value).and_then(crate::stream_element)
                            .is_some_and(|element| matches!(result, crate::CallResult::Value(value)
                                if value.ty == ResolvedTy::named_builtin(hew_types::BuiltinType::Option, vec![element.clone()])
                                    && OwnKind::of_ty(&value.ty, variants.facts) == Ok(value.own))))
                }
                crate::SuspendKind::StreamSend { park } => {
                    // Accepted, closed, then timed out (parking, carrying the
                    // committed byte count) or full (nonparking).
                    resumes.len() == 3
                        && if *park {
                            matches!(result, crate::CallResult::Value(value)
                                if value.ty == ResolvedTy::I64 && value.own == OwnKind::None)
                        } else {
                            matches!(result, crate::CallResult::Unit)
                        }
                        && matches!(inputs.as_slice(), [sink, value]
                            if sink.decision == crate::BoundaryDecision::Borrow
                            && value.decision == crate::BoundaryDecision::Move
                            && types.get(&sink.operand.value).and_then(crate::sink_element)
                                .is_some_and(|element| types.get(&value.operand.value) == Some(element)))
                }
                crate::SuspendKind::Join { .. } => {
                    inputs.is_empty()
                        && resumes.len() == 1
                        && matches!(result, crate::CallResult::Unit)
                }
                crate::SuspendKind::Select { has_timeout, .. } => {
                    let tasks = if *has_timeout {
                        inputs.split_last().and_then(|(duration, tasks)| {
                            (duration.decision == crate::BoundaryDecision::Copy
                                && types.get(&duration.operand.value)
                                    == Some(&ResolvedTy::Duration))
                            .then_some(tasks)
                        })
                    } else {
                        Some(inputs.as_slice())
                    };
                    resumes.len() == 1
                        && matches!(result, crate::CallResult::Value(value)
                            if value.ty == ResolvedTy::I64 && value.own == crate::OwnKind::None)
                        && tasks.is_some_and(|tasks| {
                            let mut inputs = tasks.iter().peekable();
                            while let Some(input) = inputs.next() {
                                let Some(ty) = types.get(&input.operand.value) else { return false };
                                if input.decision != crate::BoundaryDecision::Borrow {
                                    return false;
                                }
                                if hew_types::runtime_call::IoHandleKind::Connection.matches(ty) {
                                    inputs.next_if(|cap| cap.decision == crate::BoundaryDecision::Copy
                                        && types.get(&cap.operand.value) == Some(&ResolvedTy::I64));
                                } else if !matches!(ty, ResolvedTy::Task(_))
                                    && crate::stream_element(ty).is_none()
                                    && !ty.is_builtin(hew_types::BuiltinType::ActorCall) {
                                    return false;
                                }
                            }
                            *has_timeout || !tasks.is_empty()
                        })
                }
                _ => false,
            };
            if !valid {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidTerminator {
                        reason: format!(
                            "{kind:?} suspension has no matching input/result/resume contract"
                        ),
                    },
                ));
            }
        }
    }
}

#[derive(Clone, Copy)]
enum DefinitionPoint {
    BlockEntry,
    Operation(usize),
    NormalEdge,
}

#[allow(clippy::too_many_arguments, reason = "small verifier transfer helper")]
fn verify_uses(
    function: &SemFunction,
    dominators: &crate::Dominators,
    definitions: &HashMap<ValueId, (BlockId, DefinitionPoint)>,
    use_block: BlockId,
    use_index: Option<usize>,
    uses: Vec<(ValueId, bool)>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    for (value, on_call_normal_edge) in uses {
        let Some((definition, definition_index)) = definitions.get(&value) else {
            diagnostics.push(diag(function, SirDiagnosticKind::UndefinedValue(value)));
            continue;
        };
        if matches!(definition_index, DefinitionPoint::NormalEdge) {
            if definition != &use_block || !on_call_normal_edge {
                diagnostics.push(diag(
                    function,
                    SirDiagnosticKind::InvalidCallResultUse {
                        value,
                        definition: *definition,
                        use_block,
                    },
                ));
            }
            continue;
        }
        if definition == &use_block {
            if let (DefinitionPoint::Operation(definition_index), Some(use_index)) =
                (definition_index, use_index)
            {
                if definition_index >= &use_index {
                    diagnostics.push(diag(
                        function,
                        SirDiagnosticKind::UseBeforeDefinition {
                            value,
                            block: use_block,
                        },
                    ));
                }
            }
            continue;
        }
        if !dominators.dominates(*definition, use_block) {
            diagnostics.push(diag(
                function,
                SirDiagnosticKind::NonDominatingUse {
                    value,
                    definition: *definition,
                    use_block,
                },
            ));
        }
    }
}

fn record_value(
    function: &SemFunction,
    value: ValueId,
    values: &mut HashSet<ValueId>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    if !values.insert(value) {
        diagnostics.push(diag(function, SirDiagnosticKind::DuplicateValue(value)));
    }
}

/// §1.2: a value's ownership kind is decided by one rule, and this reads that
/// rule's answer back off the definition.
///
/// `expected` comes from the same derivation the lowering used —
/// [`OwnKind::of_param`] for a parameter, whose header slot decides before its
/// type's class does, `Guaranteed` for a local borrow producer, and
/// [`OwnKind::of_ty`] for every other definition.
/// Without the audit `own` is a free field the lowering writes and nothing
/// reads, so an `i64` could present as `Owned`, and a `Guaranteed` could ride
/// on a value no borrow produced. A type neither the fact table nor §1.1 can
/// decide is refused for the same reason the lowering refuses it: there is no
/// default kind.
///
fn verify_own_kind(
    function: &SemFunction,
    value: ValueId,
    ty: &ResolvedTy,
    own: crate::OwnKind,
    expected: Result<crate::OwnKind, String>,
    diagnostics: &mut Vec<SirDiagnostic>,
) {
    match expected {
        Ok(expected) if expected == own => {}
        Ok(expected) => diagnostics.push(diag(
            function,
            SirDiagnosticKind::OwnershipKind {
                value,
                reason: format!(
                    "value is declared {own:?} but the class of `{}` gives it {expected:?}",
                    ty.user_facing()
                ),
            },
        )),
        Err(error) => diagnostics.push(diag(
            function,
            SirDiagnosticKind::OwnershipKind {
                value,
                reason: error,
            },
        )),
    }
}

/// Where the program can meet an unmet linear obligation. A temporary's is
/// the expression that produced it. A library body's belongs to the program's
/// call that instantiated it, where the argument can change.
pub(crate) fn at_user_source(
    module: &SemModule,
    function: &SemFunction,
    mut diagnostics: Vec<SirDiagnostic>,
) -> Vec<SirDiagnostic> {
    if !matches!(
        function.source_origin,
        crate::FunctionSourceOrigin::Foreign(_)
    ) {
        for diagnostic in &mut diagnostics {
            if let SirDiagnosticKind::UnconsumedLinear {
                temporary: Some(value),
                span,
                ..
            } = &mut diagnostic.kind
            {
                if let Some(source) = function
                    .definition_provenance(*value)
                    .and_then(|provenance| module.debug.site_source(provenance))
                {
                    span.clone_from(&source.span);
                }
            }
        }
        return diagnostics;
    }
    // The search reads every function of the program.
    if !diagnostics
        .iter()
        .any(|diagnostic| matches!(diagnostic.kind, SirDiagnosticKind::UnconsumedLinear { .. }))
    {
        return diagnostics;
    }
    let Some((span, origin)) = user_request_site(module, function.callable) else {
        return diagnostics;
    };
    for diagnostic in &mut diagnostics {
        if let SirDiagnosticKind::UnconsumedLinear {
            binding,
            span: at,
            source_origin,
            ..
        } = &mut diagnostic.kind
        {
            // The library's own binding names mean nothing at the call.
            *binding = None;
            at.clone_from(&span);
            source_origin.clone_from(&origin);
        }
    }
    diagnostics
}

/// The first call outside library code on a path that reaches `callable`.
fn user_request_site(
    module: &SemModule,
    callable: crate::CallableId,
) -> Option<(std::ops::Range<usize>, crate::FunctionSourceOrigin)> {
    let mut pending = vec![callable];
    let mut seen = HashSet::from_iter([callable]);
    while let Some(callee) = pending.pop() {
        for caller in &module.functions {
            for block in &caller.blocks {
                if !matches!(&block.terminator, SemTerminator::Call { callee: target, .. } if *target == callee)
                {
                    continue;
                }
                if matches!(
                    caller.source_origin,
                    crate::FunctionSourceOrigin::Foreign(_)
                ) {
                    if seen.insert(caller.callable) {
                        pending.push(caller.callable);
                    }
                    continue;
                }
                let site = match &block.terminator_provenance {
                    crate::Provenance::Site(site) | crate::Provenance::Pattern(site) => Some(*site),
                    crate::Provenance::Derived(sites) => sites.first().copied(),
                    crate::Provenance::Synthesized => None,
                };
                let span = site
                    .and_then(|site| module.debug.coverage_sites.get(&site))
                    .map_or_else(|| caller.span.clone(), |source| source.span.clone());
                return Some((span, caller.source_origin.clone()));
            }
        }
    }
    None
}

fn diag(function: &SemFunction, kind: SirDiagnosticKind) -> SirDiagnostic {
    SirDiagnostic {
        function: function.name.clone(),
        callable: Some(function.callable),
        kind,
    }
}

fn module_diag(kind: SirDiagnosticKind) -> SirDiagnostic {
    SirDiagnostic {
        function: "<module>".to_string(),
        callable: None,
        kind,
    }
}

fn uses_in_op(function: &SemFunction, op: &crate::SemOp) -> Vec<(ValueId, bool)> {
    let mut uses = Vec::new();
    op.visit_operands(|_, operand| uses.push((operand.value, false)));
    op.kind.visit_places(|id| {
        if let Some(crate::PlaceDecl {
            origin:
                crate::PlaceOrigin::Capture { environment, .. }
                | crate::PlaceOrigin::ActorState {
                    state: environment, ..
                },
            ..
        }) = crate::projection::declaration(&function.places, id)
        {
            uses.push((*environment, false));
        } else if let Ok((crate::OwnerRoot::Value(root), _)) =
            crate::projection::place_path(&function.places, id)
        {
            uses.push((root, false));
        }
    });
    uses
}

fn uses_in_terminator(term: &SemTerminator) -> Vec<(ValueId, bool)> {
    let mut uses = Vec::new();
    // The canonical visitor orders control inputs before normal-edge
    // arguments. Only that interval can see the terminator result.
    let normal_slots = match term {
        SemTerminator::Materialize {
            operation, normal, ..
        } => {
            let mut inputs = 0;
            operation.visit_operands(|_, _| inputs += 1);
            inputs..inputs + normal.args.len()
        }
        SemTerminator::Call { args, normal, .. } => {
            args.len()..args.len() + normal.as_ref().map_or(0, |edge| edge.args.len())
        }
        SemTerminator::WireCodec { args, normal, .. }
        | SemTerminator::RtCall { args, normal, .. }
        | SemTerminator::ExternCall { args, normal, .. }
        | SemTerminator::ActorCall { args, normal, .. }
        | SemTerminator::ValueCall { args, normal, .. } => {
            args.len()..args.len() + normal.args.len()
        }
        SemTerminator::IndirectCall { args, normal, .. }
        | SemTerminator::DynCall { args, normal, .. } => {
            let start = 1 + args.len();
            start..start + normal.as_ref().map_or(0, |edge| edge.args.len())
        }
        SemTerminator::CheckedBinary { normal, .. } => 2..2 + normal.args.len(),
        SemTerminator::RecoverFault { normal, .. } => 0..normal.args.len(),
        // A suspension's result is defined on every resume: a stream send's
        // committed count reaches its timed-out resume, not the first.
        SemTerminator::Suspend {
            inputs, resumes, ..
        } => inputs.len()..inputs.len() + resumes.iter().map(|edge| edge.args.len()).sum::<usize>(),
        SemTerminator::SwitchVariant { arms, .. } => {
            let end = 1 + arms.iter().map(|arm| arm.target.args.len()).sum::<usize>();
            1..end
        }
        _ => 0..0,
    };
    // A `var self` call's handback is defined on its unwind edge instead,
    // whose arguments follow the normal-edge interval.
    let handback = term.call_handback().map(|def| def.id);
    term.visit_operands(|slot, operand| {
        let slot = slot.0 as usize;
        let on_defining_edge = if Some(operand.value) == handback {
            slot >= normal_slots.end
        } else {
            normal_slots.contains(&slot)
        };
        uses.push((operand.value, on_defining_edge));
    });
    uses
}

#[cfg(test)]
mod operation_tests {
    use super::{
        verify_cfg_discard_safety, verify_function, CfgDiscardSafetyReason, SirDiagnosticKind,
    };
    use crate::ownership::OwnKind;
    use crate::{
        BlockArg, BlockId, CallableId, Edge, FunctionSourceOrigin, OpId, Operand, Provenance,
        SemBlock, SemFunction, SemOp, SemOpKind, SemTerminator, UseSite, ValueDef, ValueId,
    };
    use hew_hir::ItemId;
    use hew_parser::ast::BinaryOp;
    use hew_types::{DefId, ResolvedTy};

    fn operand(value: u32) -> Operand {
        Operand {
            value: ValueId(value),
        }
    }

    fn returned(value: u32) -> crate::BoundaryOperand {
        crate::BoundaryOperand {
            operand: operand(value),
            decision: crate::BoundaryDecision::Move,
        }
    }

    fn param(value: u32, ty: ResolvedTy) -> BlockArg {
        BlockArg {
            value: ValueId(value),
            ty,
            own: OwnKind::None,
        }
    }

    #[test]
    fn verifier_rejects_non_scalar_binary_equality() {
        let function = SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("bad_equality"),
            name: "bad_equality".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![param(
                0,
                ResolvedTy::Tuple(vec![ResolvedTy::I64, ResolvedTy::I64]),
            )],
            return_ty: ResolvedTy::Bool,
            entry: BlockId(0),
            blocks: vec![SemBlock {
                terminator_provenance: Provenance::Synthesized,
                id: BlockId(0),
                args: Vec::new(),
                ops: vec![SemOp {
                    id: OpId(0),
                    results: vec![ValueDef {
                        id: ValueId(1),
                        ty: ResolvedTy::Bool,
                        own: OwnKind::None,
                    }],
                    kind: SemOpKind::Binary {
                        op: BinaryOp::Equal,
                        lhs: operand(0),
                        rhs: operand(0),
                    },
                    provenance: Provenance::Synthesized,
                }],
                terminator: SemTerminator::Return {
                    value: Some(returned(1)),
                },
            }],
            places: Vec::new(),
            bindings: Vec::new(),
        };

        let diagnostics = verify_function(&function);
        assert!(diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidOperation { reason, .. }
                if reason.contains("binary equality requires two scalar operands")
        )));
    }

    /// A discarded block whose ops discharge an ownership obligation is unsafe
    /// to discard: the obligation would never be consumed on the surviving
    /// path. The obligation is named by the operation now, not by a mode on the
    /// operand it reads.
    #[test]
    fn records_a_discarded_ownership_discharge_as_a_drop_obligation() {
        let original = SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("discarded_drop_obligation"),
            name: "discarded_drop_obligation".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![param(0, ResolvedTy::Bool), param(1, ResolvedTy::I64)],
            return_ty: ResolvedTy::I64,
            entry: BlockId(0),
            places: Vec::new(),
            bindings: Vec::new(),
            blocks: vec![
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(0),
                    args: Vec::new(),
                    ops: Vec::new(),
                    terminator: SemTerminator::Branch {
                        condition: operand(0),
                        then_target: Edge {
                            target: BlockId(1),
                            args: Vec::new(),
                        },
                        else_target: Edge {
                            target: BlockId(2),
                            args: Vec::new(),
                        },
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(1),
                    args: Vec::new(),
                    ops: Vec::new(),
                    terminator: SemTerminator::Return {
                        value: Some(returned(1)),
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(2),
                    args: Vec::new(),
                    ops: vec![SemOp {
                        id: OpId(0),
                        results: Vec::new(),
                        kind: SemOpKind::DestroyValue { value: operand(1) },
                        provenance: Provenance::Synthesized,
                    }],
                    terminator: SemTerminator::Return {
                        value: Some(returned(1)),
                    },
                },
            ],
        };
        let mut rewritten = original.clone();
        rewritten.blocks[0].terminator = SemTerminator::Goto(Edge {
            target: BlockId(1),
            args: Vec::new(),
        });

        let diagnostics = verify_cfg_discard_safety(
            &original,
            &crate::build_cfg_index(&original),
            &crate::build_cfg_index(&rewritten),
        );
        assert!(diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::UnsafeCfgDiscard {
                block: BlockId(2),
                reason: CfgDiscardSafetyReason::DropObligationUse {
                    site: UseSite::Operation { op: OpId(0), .. }
                }
            }
        )));
    }

    /// The counterfactual: a discarded block whose ops read their operands
    /// without transferring an obligation is not reported for one.
    #[test]
    fn a_discarded_pure_block_is_not_a_drop_obligation() {
        let original = SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("discarded_pure_block"),
            name: "discarded_pure_block".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![param(0, ResolvedTy::Bool), param(1, ResolvedTy::I64)],
            return_ty: ResolvedTy::I64,
            entry: BlockId(0),
            places: Vec::new(),
            bindings: Vec::new(),
            blocks: vec![
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(0),
                    args: Vec::new(),
                    ops: Vec::new(),
                    terminator: SemTerminator::Branch {
                        condition: operand(0),
                        then_target: Edge {
                            target: BlockId(1),
                            args: Vec::new(),
                        },
                        else_target: Edge {
                            target: BlockId(2),
                            args: Vec::new(),
                        },
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(1),
                    args: Vec::new(),
                    ops: Vec::new(),
                    terminator: SemTerminator::Return {
                        value: Some(returned(1)),
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(2),
                    args: Vec::new(),
                    ops: vec![SemOp {
                        id: OpId(0),
                        results: vec![crate::ValueDef {
                            id: ValueId(2),
                            ty: ResolvedTy::I64,
                            own: OwnKind::None,
                        }],
                        kind: SemOpKind::ConstInteger(7),
                        provenance: Provenance::Synthesized,
                    }],
                    terminator: SemTerminator::Return {
                        value: Some(returned(2)),
                    },
                },
            ],
        };
        let mut rewritten = original.clone();
        rewritten.blocks[0].terminator = SemTerminator::Goto(Edge {
            target: BlockId(1),
            args: Vec::new(),
        });

        let diagnostics = verify_cfg_discard_safety(
            &original,
            &crate::build_cfg_index(&original),
            &crate::build_cfg_index(&rewritten),
        );
        assert!(!diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::UnsafeCfgDiscard {
                reason: CfgDiscardSafetyReason::DropObligationUse { .. },
                ..
            }
        )));
    }
}

#[cfg(test)]
mod parameter_own_kind_tests {
    use super::{callable_context, verify_function_with_context, SirDiagnosticKind};
    use crate::ownership::{OwnKind, TypeFactTable};
    use crate::{
        BlockArg, BlockId, CallableId, CallableInstance, FunctionSourceOrigin, SemAbiParam,
        SemBlock, SemCallConv, SemCallable, SemCallableKind, SemFunction, SemParamPassing,
        SemSignature, SemTerminator, ValueId,
    };
    use hew_hir::ItemId;
    use hew_types::{DefId, ResolvedTy, TypeFactContext, TypeFactService};
    use std::collections::BTreeMap;

    fn function(ty: ResolvedTy, own: OwnKind) -> SemFunction {
        SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("takes_one_parameter"),
            name: "takes_one_parameter".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![BlockArg {
                value: ValueId(0),
                ty,
                own,
            }],
            return_ty: ResolvedTy::Unit,
            entry: BlockId(0),
            places: Vec::new(),
            bindings: Vec::new(),
            blocks: vec![SemBlock {
                terminator_provenance: crate::Provenance::Synthesized,
                id: BlockId(0),
                args: Vec::new(),
                ops: Vec::new(),
                terminator: SemTerminator::Return { value: None },
            }],
        }
    }

    fn callable(function: &SemFunction, passing: SemParamPassing) -> SemCallable {
        SemCallable {
            id: function.callable,
            function: function.id,
            declaration: function.declaration,
            instance: CallableInstance::Monomorphic,
            symbol: function.name.clone(),
            source_origin: function.source_origin.clone(),
            signature: SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: function
                    .params
                    .iter()
                    .map(|parameter| SemAbiParam {
                        ty: parameter.ty.clone(),
                        passing,
                        caller_visible_projection: false,
                    })
                    .collect(),
                return_ty: function.return_ty.clone(),
            },
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        }
    }

    /// Is there a §1.2 ownership-kind finding about the one parameter?
    fn kind_finding(diagnostics: &[crate::SirDiagnostic]) -> Option<&str> {
        diagnostics
            .iter()
            .find_map(|diagnostic| match &diagnostic.kind {
                SirDiagnosticKind::OwnershipKind { value, reason } if *value == ValueId(0) => {
                    Some(reason.as_str())
                }
                _ => None,
            })
    }

    /// §1.2 rule 3: a `Borrow` header slot makes the parameter `Guaranteed` for
    /// the whole body whatever its type's class says. A `string` in that slot
    /// carrying the class's `Owned` contradicts the slot, and the audit says so.
    #[test]
    fn verifier_refuses_a_borrow_slot_parameter_the_class_kind_contradicts() {
        let function = function(ResolvedTy::String, OwnKind::Owned);
        let callables = vec![callable(&function, SemParamPassing::Borrow)];
        let defs = hew_types::DefTable::fixture();
        let release_effects = BTreeMap::new();
        let context = callable_context(
            &defs,
            &callables,
            &[],
            &[],
            &[],
            &[],
            &[],
            &[],
            &release_effects,
        );
        let diagnostics = verify_function_with_context(
            &hew_types::DefTable::fixture(),
            &function,
            Some(&context),
            &TypeFactTable::new(),
            &[],
            &[],
            &BTreeMap::new(),
        );
        let reason = kind_finding(&diagnostics).expect("a Borrow slot refuses an Owned parameter");
        assert!(reason.contains("Guaranteed"), "{reason}");
    }

    /// The counterfactual: the same parameter in the same slot, carrying the
    /// kind rule 3 gives it, is admitted. The finding above is about the slot
    /// disagreement and not about `Borrow` being unrepresentable.
    #[test]
    fn verifier_admits_a_borrow_slot_parameter_that_is_guaranteed() {
        let function = function(ResolvedTy::String, OwnKind::Guaranteed);
        let callables = vec![callable(&function, SemParamPassing::Borrow)];
        let defs = hew_types::DefTable::fixture();
        let release_effects = BTreeMap::new();
        let context = callable_context(
            &defs,
            &callables,
            &[],
            &[],
            &[],
            &[],
            &[],
            &[],
            &release_effects,
        );
        let diagnostics = verify_function_with_context(
            &hew_types::DefTable::fixture(),
            &function,
            Some(&context),
            &TypeFactTable::new(),
            &[],
            &[],
            &BTreeMap::new(),
        );
        assert_eq!(None, kind_finding(&diagnostics));
    }

    /// The same body in a `ReadOnly` slot takes the class table's answer, so
    /// `Guaranteed` is the wrong kind there. Rule 3 reads the slot rather than
    /// making `Guaranteed` always acceptable on a parameter.
    #[test]
    fn verifier_refuses_a_read_only_slot_parameter_that_claims_guaranteed() {
        let function = function(ResolvedTy::String, OwnKind::Guaranteed);
        let callables = vec![callable(&function, SemParamPassing::ReadOnly)];
        let defs = hew_types::DefTable::fixture();
        let release_effects = BTreeMap::new();
        let context = callable_context(
            &defs,
            &callables,
            &[],
            &[],
            &[],
            &[],
            &[],
            &[],
            &release_effects,
        );
        let mut facts = TypeFactService::new(TypeFactContext::default(), TypeFactTable::new());
        facts.require(&ResolvedTy::String).unwrap();
        let diagnostics = verify_function_with_context(
            &hew_types::DefTable::fixture(),
            &function,
            Some(&context),
            facts.rows(),
            &[],
            &[],
            &BTreeMap::new(),
        );
        let reason =
            kind_finding(&diagnostics).expect("a ReadOnly slot refuses a Guaranteed parameter");
        assert!(reason.contains("Owned"), "{reason}");
    }

    /// The negative control for the deleted `ReadOnly` default: with no callable
    /// table there is no header slot, so rule 3 has no ABI fact to audit
    /// against and the parameter is refused. Defaulting to `ReadOnly` admitted
    /// this `i64` silently, and would have admitted a `Borrow` slot's
    /// `Guaranteed` parameter as `Owned`.
    #[test]
    fn verifier_refuses_a_parameter_whose_header_slot_it_cannot_read() {
        let function = function(ResolvedTy::I64, OwnKind::None);
        let diagnostics = verify_function_with_context(
            &hew_types::DefTable::fixture(),
            &function,
            None,
            &TypeFactTable::new(),
            &[],
            &[],
            &BTreeMap::new(),
        );
        let reason =
            kind_finding(&diagnostics).expect("no callable table means no slot to audit against");
        assert!(reason.contains("no header slot"), "{reason}");
    }
}

#[cfg(test)]
mod binding_table_tests {
    use super::{verify_function, SirDiagnosticKind};
    use crate::ownership::{Binding, BindingId, BindingTarget};
    use crate::{
        BlockId, CallableId, FunctionSourceOrigin, SemBlock, SemFunction, SemTerminator, ValueId,
    };
    use hew_hir::ItemId;
    use hew_types::{DefId, ResolvedTy};

    fn function(bindings: Vec<Binding>) -> SemFunction {
        SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("named"),
            name: "named".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: Vec::new(),
            return_ty: ResolvedTy::Unit,
            entry: BlockId(0),
            places: Vec::new(),
            bindings,
            blocks: vec![SemBlock {
                terminator_provenance: crate::Provenance::Synthesized,
                id: BlockId(0),
                args: Vec::new(),
                ops: Vec::new(),
                terminator: SemTerminator::Return { value: None },
            }],
        }
    }

    fn binding(name: &str, value: u32) -> Binding {
        Binding {
            hir_id: None,
            id: BindingId(0),
            name: name.to_string(),
            span: 0..0,
            mutable: false,
            target: BindingTarget::Value(ValueId(value)),
            origin: crate::BindingOrigin::Authored,
        }
    }

    /// §1.6 reads the binding table to give a wall the user's own name for the
    /// value it refuses. A row naming a value this body never defines cannot be
    /// resolved, so the wall would silently lose the name; the verifier refuses
    /// the row instead.
    #[test]
    fn verifier_refuses_a_binding_naming_a_value_the_body_never_defines() {
        let diagnostics = verify_function(&function(vec![binding("ghost", 7)]));
        assert!(
            diagnostics.iter().any(|diagnostic| matches!(
                &diagnostic.kind,
                SirDiagnosticKind::UnknownBinding { name, target }
                    if name == "ghost" && *target == BindingTarget::Value(ValueId(7))
            )),
            "{diagnostics:#?}"
        );
    }

    /// The counterfactual: an empty table raises nothing, so the rule is about
    /// the unresolvable row and not about carrying bindings at all.
    #[test]
    fn verifier_admits_a_body_whose_binding_table_is_empty() {
        let diagnostics = verify_function(&function(Vec::new()));
        assert!(
            !diagnostics.iter().any(|diagnostic| matches!(
                diagnostic.kind,
                SirDiagnosticKind::UnknownBinding { .. }
            )),
            "{diagnostics:#?}"
        );
    }
}

#[cfg(test)]
mod mutation_root_tests {
    use super::callable_mutation_permitted;
    use crate::ownership::{OwnKind, PlaceDecl, PlaceId, PlaceOrigin};
    use crate::{
        BlockArg, BlockId, CallableId, Edge, FunctionSourceOrigin, Operand, SemBlock, SemFunction,
        SemOp, SemOpKind, SemTerminator, ValueDef, ValueId,
    };
    use hew_hir::ItemId;
    use hew_types::{DefId, ResolvedTy};

    const LOAN: ValueId = ValueId(0);
    const COPY: ValueId = ValueId(1);
    const HEADER: ValueId = ValueId(2);

    fn edge(target: u32, value: ValueId) -> Edge {
        Edge {
            target: BlockId(target),
            args: vec![Operand { value }],
        }
    }

    fn block(id: u32, args: Vec<BlockArg>, ops: Vec<SemOp>, terminator: SemTerminator) -> SemBlock {
        SemBlock {
            id: BlockId(id),
            args,
            ops,
            terminator,
            terminator_provenance: crate::Provenance::Synthesized,
        }
    }

    fn load(id: u32, value: ValueId, own: OwnKind, kind: SemOpKind) -> SemOp {
        SemOp {
            id: crate::OpId(id),
            results: vec![ValueDef {
                id: value,
                ty: ResolvedTy::I64,
                own,
            }],
            kind,
            provenance: crate::Provenance::Synthesized,
        }
    }

    /// A loop whose header argument is the value a mutable call would
    /// receive: the entry edge passes `entry` and the back edge `back`. The
    /// entry block holds a loan of the local place and a copy read from it.
    fn looped(entry: ValueId, back: ValueId) -> SemFunction {
        let place = PlaceId(0);
        SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("looped"),
            name: "looped".to_string(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: Vec::new(),
            return_ty: ResolvedTy::Unit,
            entry: BlockId(0),
            places: vec![PlaceDecl {
                id: place,
                ty: ResolvedTy::I64,
                origin: PlaceOrigin::Local,
            }],
            bindings: Vec::new(),
            blocks: vec![
                block(
                    0,
                    Vec::new(),
                    vec![
                        load(
                            0,
                            LOAN,
                            OwnKind::Guaranteed,
                            SemOpKind::LoadBorrow { place },
                        ),
                        load(1, COPY, OwnKind::None, SemOpKind::LoadCopy { place }),
                    ],
                    SemTerminator::Goto(edge(1, entry)),
                ),
                block(
                    1,
                    vec![BlockArg {
                        value: HEADER,
                        ty: ResolvedTy::I64,
                        own: OwnKind::None,
                    }],
                    Vec::new(),
                    SemTerminator::Branch {
                        condition: Operand { value: COPY },
                        then_target: edge(1, back),
                        else_target: Edge {
                            target: BlockId(2),
                            args: Vec::new(),
                        },
                    },
                ),
                block(
                    2,
                    Vec::new(),
                    Vec::new(),
                    SemTerminator::Return { value: None },
                ),
            ],
        }
    }

    #[test]
    fn a_loop_argument_every_edge_feeds_a_place_loan_is_admitted() {
        assert!(callable_mutation_permitted(
            &looped(LOAN, HEADER),
            HEADER,
            None
        ));
    }

    #[test]
    fn a_loop_argument_the_entry_feeds_a_copy_is_refused() {
        assert!(!callable_mutation_permitted(
            &looped(COPY, HEADER),
            HEADER,
            None
        ));
    }

    #[test]
    fn a_loop_argument_the_back_edge_feeds_a_copy_is_refused() {
        assert!(!callable_mutation_permitted(
            &looped(LOAN, COPY),
            HEADER,
            None
        ));
    }
}
