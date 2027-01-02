//! Concrete callable environments, independent of storage layout and ABI.

use hew_hir::{BindingId, HirNodeId};
use hew_types::{
    CallableCallMode, CallableCapabilities, ClosureCaptureAccess, ClosureCaptureConsumption,
    ResolvedTy, TypeInstanceKey, ValueClass,
};

use crate::ownership::TypeFactTable;
use crate::{
    AggregateFieldRecipe, AggregateShapeRef, CallableId, CallableInstance, OwnKind, SemAbiParam,
    SemCallableKind, SemModule, SemParamPassing, SemSignature,
};

/// Canonical position of a concrete closure environment in its module.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClosureId(pub u32);

/// A literal belongs to an exact enclosing instance, including specialization.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClosureInstanceKey {
    pub enclosing: CallableId,
    pub literal: HirNodeId,
}

/// Checked callable origins projected into concrete semantic instances.
/// Consuming invocation also releases the descriptor-owned environment.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallableTargets {
    pub known: Vec<CallableId>,
    pub may_be_unknown: bool,
    /// A higher-order call can have a stricter effect than its possible
    /// targets. The application includes the actual callback arguments.
    pub application: Option<hew_types::check::effects::SuspensionEffect>,
}

impl CallableTargets {
    /// Targets whose bodies must be checked before invoking this value in a defer.
    /// An open set also needs a non-suspending callable contract.
    ///
    /// # Errors
    /// An open set with an unbounded suspension effect cannot run during cleanup.
    pub fn deferred_callees(&self, ty: &ResolvedTy) -> Result<&[CallableId], &'static str> {
        if let Some(effect) = self.application {
            return match effect {
                hew_types::check::effects::SuspensionEffect::Never => Ok(&[]),
                hew_types::check::effects::SuspensionEffect::MaySuspend => {
                    Err("defer indirect call may suspend")
                }
            };
        }
        if (self.may_be_unknown || self.known.is_empty())
            && !callable_parts(ty).is_ok_and(|(_, _, capabilities)| {
                !matches!(
                    capabilities.wait,
                    hew_types::CallableWait::Suspends | hew_types::CallableWait::Parameter
                )
            })
        {
            return Err("defer indirect call has no proven non-suspending target");
        }
        Ok(&self.known)
    }
}

impl Default for CallableTargets {
    fn default() -> Self {
        Self {
            known: Vec::new(),
            may_be_unknown: true,
            application: None,
        }
    }
}

/// One checker-selected environment field in declaration order.
/// Acquisition is expressed by the construction operand's copy or move.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemCaptureField {
    pub binding: BindingId,
    pub ty: ResolvedTy,
    pub access: ClosureCaptureAccess,
    pub consumption: ClosureCaptureConsumption,
}

/// One concrete application shared by callable environment descriptors.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CallableSpecializationId(pub u32);

/// A concrete body borrowing or consuming its family's single environment.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemClosureEntry {
    pub body: CallableId,
    pub specialization: Option<CallableSpecializationId>,
}

/// The semantic identity and contents of one owned closure environment.
/// Its body signature starts with this exact closure type as receiver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemClosure {
    /// Exact source producer refinement for generator construction.
    pub generator_type: Option<ResolvedTy>,
    /// The source location of the generator or closure literal, when authored.
    pub origin: Option<SourceSite>,
    pub id: ClosureId,
    pub instance: ClosureInstanceKey,
    pub entries: Vec<SemClosureEntry>,
    pub ty: ResolvedTy,
    pub fields: Vec<SemCaptureField>,
}

/// A byte range and the source file it indexes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceSite {
    pub span: std::ops::Range<usize>,
    pub source: crate::FunctionSourceOrigin,
}

/// Read the checker-owned signature and capabilities of a callable value.
///
/// # Errors
/// Refuses non-callable types instead of interpreting their storage as a callable.
pub fn callable_parts(
    ty: &ResolvedTy,
) -> Result<
    (
        &[hew_types::CallableParameter<ResolvedTy>],
        &ResolvedTy,
        CallableCapabilities,
    ),
    String,
> {
    match ty.callable_body() {
        ResolvedTy::Function {
            params,
            ret,
            capabilities,
        }
        | ResolvedTy::Closure {
            params,
            ret,
            capabilities,
            ..
        } => Ok((params, ret, *capabilities)),
        _ => Err(format!(
            "`{}` has no callable value contract",
            ty.user_facing()
        )),
    }
}

/// Derive a value invocation signature from exact semantic type facts.
/// The environment receiver is separate from the source argument list.
///
/// # Errors
/// Refuses a non-callable type or an argument without concrete ownership facts.
pub fn callable_value_signature(
    ty: &ResolvedTy,
    facts: &TypeFactTable,
) -> Result<SemSignature, String> {
    let (params, ret, _) = callable_parts(ty)?;
    Ok(SemSignature {
        failure_domain: hew_types::CallableFailureDomain::HewFault,
        params: params
            .iter()
            .map(|parameter| {
                let ty = &parameter.ty;
                let passing = match OwnKind::of_ty(ty, facts)? {
                    OwnKind::Owned
                        if parameter.ownership == hew_types::ParameterOwnership::Consume =>
                    {
                        SemParamPassing::Consume
                    }
                    OwnKind::Owned => SemParamPassing::Borrow,
                    OwnKind::None => SemParamPassing::ReadOnly,
                    OwnKind::Guaranteed => {
                        return Err(
                            "a concrete argument type cannot own a borrow-only kind".to_string()
                        )
                    }
                };
                Ok(SemAbiParam {
                    ty: ty.clone(),
                    passing,
                    caller_visible_projection: false,
                })
            })
            .collect::<Result<_, String>>()?,
        return_ty: ret.clone(),
    })
}

/// Why a callable or generator view is refused.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CoercionRefusal {
    /// The source can hold a linear value that the target's drop would
    /// release without a consuming call. The message is user-facing.
    LinearErasure(String),
    /// The view changes the checked contract, which the checker never admits.
    Contract(String),
}

impl CoercionRefusal {
    fn linear_erasure(source: &ResolvedTy, target: &ResolvedTy) -> Self {
        Self::LinearErasure(hew_types::linear_erasure_message(source, target))
    }
}

impl From<String> for CoercionRefusal {
    fn from(message: String) -> Self {
        Self::Contract(message)
    }
}

impl From<&str> for CoercionRefusal {
    fn from(message: &str) -> Self {
        Self::Contract(message.to_owned())
    }
}

impl From<CoercionRefusal> for String {
    fn from(refusal: CoercionRefusal) -> Self {
        match refusal {
            CoercionRefusal::LinearErasure(message) | CoercionRefusal::Contract(message) => message,
        }
    }
}

/// Verify a callable or generator view, whichever the source is.
///
/// # Errors
/// Refuses invented capabilities, changed capture shapes or producers, and
/// erased linear duties.
pub fn verify_value_coercion(
    source: &ResolvedTy,
    target: &ResolvedTy,
    facts: &TypeFactTable,
) -> Result<(), CoercionRefusal> {
    if generator_parts(source).is_some() {
        verify_generator_coercion(source, target, facts)
    } else {
        verify_callable_coercion(source, target, facts)
    }
}

/// Verify capability weakening without changing callable arguments or results.
///
/// # Errors
/// Refuses invented capabilities, changed capture shapes and erased linear duties.
pub fn verify_callable_coercion(
    source: &ResolvedTy,
    target: &ResolvedTy,
    facts: &TypeFactTable,
) -> Result<(), CoercionRefusal> {
    let alpha_source = match (source, target) {
        (ResolvedTy::GenericCallable { .. }, ResolvedTy::GenericCallable { parameters, .. }) => {
            let arguments: Vec<_> = parameters
                .iter()
                .map(|parameter| ResolvedTy::TypeParam {
                    name: parameter.parameter,
                })
                .collect();
            Some(
                source
                    .instantiate_callable(&arguments)
                    .ok_or("callable coercion changes quantifier arity")?,
            )
        }
        (ResolvedTy::GenericCallable { .. }, _) | (_, ResolvedTy::GenericCallable { .. }) => {
            return Err(
                "quantifier elimination requires an explicit callable specialization".into(),
            );
        }
        _ => None,
    };
    let (source_params, source_ret, source_caps) =
        callable_parts(alpha_source.as_ref().unwrap_or(source))?;
    let (target_params, target_ret, target_caps) = callable_parts(target)?;
    if source_params != target_params || source_ret != target_ret {
        return Err("callable coercion changes an invariant argument or result type".into());
    }
    if source_caps.call > target_caps.call || (!source_caps.clone && target_caps.clone) {
        return Err("callable coercion invents an invocation or Clone capability".into());
    }
    if target_caps.send && !source_caps.send && !instance_captures_are_send(source, facts) {
        return Err("callable coercion invents Send".into());
    }
    if source_caps.wait == hew_types::CallableWait::Suspends
        && !matches!(
            target_caps.wait,
            hew_types::CallableWait::Suspends | hew_types::CallableWait::Parameter
        )
    {
        return Err("callable coercion removes a possible suspension".into());
    }
    if let ResolvedTy::Closure {
        captures: target_captures,
        ..
    } = target.callable_body()
    {
        if !matches!(source.callable_body(), ResolvedTy::Closure { captures, .. } if captures == target_captures)
        {
            return Err("callable coercion invents or changes a concrete capture shape".into());
        }
    }
    let row = |ty: &ResolvedTy| {
        facts.get(&TypeInstanceKey(ty.clone())).ok_or_else(|| {
            format!(
                "callable coercion has no concrete facts for `{}`",
                ty.user_facing()
            )
        })
    };
    if row(source)?.class == ValueClass::Linear && row(target)?.class != ValueClass::Linear {
        return Err(CoercionRefusal::linear_erasure(source, target));
    }
    Ok(())
}

/// Whether every capture of the closure `source` is `Send` in this instance.
///
/// A closure in a generic function that captures a generator whose frame
/// holds a type parameter is written without `send`: the checker proves it
/// for each instance of the function, and the facts of the instantiated
/// captures carry that proof here.
fn instance_captures_are_send(source: &ResolvedTy, facts: &TypeFactTable) -> bool {
    let ResolvedTy::Closure { captures, .. } = source.callable_body() else {
        return false;
    };
    captures.iter().all(|capture| {
        facts
            .get(&TypeInstanceKey(capture.clone()))
            .is_some_and(|row| row.send == hew_types::SendFact::Known(true))
    })
}

/// Verify a generator view that retains its producer and exact output owners.
///
/// # Errors
/// An unreachable output can widen to any type. Other changes require a verified view.
pub fn verify_generator_coercion(
    source: &ResolvedTy,
    target: &ResolvedTy,
    facts: &TypeFactTable,
) -> Result<(), CoercionRefusal> {
    if let ResolvedTy::Generator {
        producers: required,
        ..
    } = target
    {
        let ResolvedTy::Generator {
            producers: supplied,
            ..
        } = source
        else {
            return Err("generator coercion cannot invent producer evidence".into());
        };
        if supplied.is_empty() || supplied.iter().any(|producer| !required.contains(producer)) {
            return Err("generator coercion changes its possible producers".into());
        }
    }
    let class = |ty: &ResolvedTy| {
        facts
            .get(&TypeInstanceKey(ty.clone()))
            .map(|row| row.class)
            .ok_or_else(|| {
                format!(
                    "generator coercion has no concrete facts for `{}`",
                    ty.user_facing()
                )
            })
    };
    if class(source)? == ValueClass::Linear && class(target)? != ValueClass::Linear {
        return Err(CoercionRefusal::linear_erasure(source, target));
    }
    let (source_yield, source_return) =
        generator_parts(source).ok_or("generator coercion requires a source generator")?;
    let (target_yield, target_return) =
        generator_parts(target).ok_or("generator coercion requires a target generator")?;
    for (source, target) in [(source_yield, target_yield), (source_return, target_return)] {
        // A generator that loops forever never publishes a return value.
        // A return-only generator likewise has no reachable yield.
        if source != target && *source != ResolvedTy::Never {
            verify_value_coercion(source, target, facts)?;
        }
    }
    Ok(())
}

impl SemClosure {
    /// Checked yield type derived from the producer's generator contract.
    #[must_use]
    pub fn generator_yield(&self) -> Option<&ResolvedTy> {
        self.generator_type
            .as_ref()?
            .generator_parts()
            .map(|(yielded, _)| yielded)
    }

    /// Derive capture ownership with the same field recipes used by aggregates.
    ///
    /// # Errors
    /// Refuses any field lacking a checker-published concrete type-fact row.
    pub fn field_recipes(
        &self,
        facts: &TypeFactTable,
    ) -> Result<Vec<AggregateFieldRecipe>, String> {
        if self.fields.is_empty() {
            return Ok(Vec::new());
        }
        let fields = ResolvedTy::Tuple(self.fields.iter().map(|field| field.ty.clone()).collect());
        crate::aggregate_field_recipes(AggregateShapeRef::Tuple, &fields, &[], facts)
    }

    /// Check the exact literal, body, capture and receiver contract.
    ///
    /// # Errors
    /// Refuses inconsistent semantic identities, field types or capabilities.
    #[allow(
        clippy::too_many_lines,
        reason = "checks one closure environment and all of its invocation entries"
    )]
    pub fn validate(&self, module: &SemModule) -> Result<(), String> {
        if module.closure(self.id) != Some(self) {
            return Err("closure identity differs from its canonical table position".to_string());
        }
        let parent = module
            .callable(self.instance.enclosing)
            .ok_or_else(|| "closure has no exact enclosing callable instance".to_string())?;
        let ResolvedTy::Closure {
            captures,
            capabilities,
            ..
        } = self.ty.callable_body()
        else {
            return Err(
                "closure descriptor requires its concrete capture-bearing type".to_string(),
            );
        };
        if captures
            != &self
                .fields
                .iter()
                .map(|field| field.ty.clone())
                .collect::<Vec<_>>()
        {
            return Err(
                "closure descriptor fields differ from its exact capture types".to_string(),
            );
        }
        let mut bindings = std::collections::BTreeSet::new();
        for field in &self.fields {
            if !bindings.insert(field.binding) {
                return Err("closure descriptor repeats a captured binding identity".to_string());
            }
            if (field.access == ClosureCaptureAccess::Var
                && capabilities.call == CallableCallMode::Read)
                || (field.consumption == ClosureCaptureConsumption::Consumed
                    && capabilities.call != CallableCallMode::Once)
            {
                return Err(
                    "closure invocation capability does not permit its capture effects".to_string(),
                );
            }
        }
        let recipes = self.field_recipes(&module.type_facts)?;
        if capabilities.clone
            && recipes
                .iter()
                .any(|field| field.clone == hew_types::CloneKind::None)
        {
            return Err("closure promises Clone for a non-cloneable captured owner".to_string());
        }
        if self.generator_type.is_some() && self.generator_yield().is_none() {
            return Err("generator producer contract has no generator type".into());
        }
        if let Some(yielded) = self.generator_yield() {
            let (params, _, capabilities) = callable_parts(&self.ty)?;
            if !params.is_empty()
                || capabilities.call != CallableCallMode::Once
                || capabilities.clone
            {
                return Err(
                    "generator producer must be a nullary non-cloneable once callable".into(),
                );
            }
            OwnKind::of_ty(yielded, &module.type_facts)?;
        }
        if !matches!(self.ty, ResolvedTy::GenericCallable { .. }) && self.entries.len() != 1 {
            return Err("monomorphic closure requires exactly one invocation entry".to_string());
        }
        let mut specializations = std::collections::BTreeSet::new();
        for entry in &self.entries {
            if !specializations.insert(entry.specialization) {
                return Err("closure repeats an invocation specialization".to_string());
            }
            let body = module
                .callable(entry.body)
                .ok_or_else(|| "closure has no exact body callable".to_string())?;
            if self.instance.enclosing.0 >= entry.body.0
                || body.instance != CallableInstance::Closure(self.id)
                || body.kind != SemCallableKind::HewClosure
                || body.function != parent.function
                || body.declaration != parent.declaration
                || body.source_origin != parent.source_origin
            {
                return Err(
                    "closure body identity or provenance differs from its enclosing instance"
                        .to_string(),
                );
            }
            let invocation_ty = match entry.specialization {
                Some(id) => self
                    .ty
                    .instantiate_callable(
                        module
                            .callable_specializations
                            .get(id.0 as usize)
                            .ok_or_else(|| {
                                "closure specialization has no type arguments".to_string()
                            })?,
                    )
                    .ok_or_else(|| {
                        "closure entry arguments disagree with its scheme".to_string()
                    })?,
                None if !matches!(self.ty, ResolvedTy::GenericCallable { .. }) => self.ty.clone(),
                None => return Err("generic closure has an unspecialized invocation".to_string()),
            };
            let mut signature = callable_value_signature(&invocation_ty, &module.type_facts)?;
            signature.params.insert(
                0,
                SemAbiParam {
                    ty: self.ty.clone(),
                    passing: match capabilities.call {
                        CallableCallMode::Read => SemParamPassing::Borrow,
                        CallableCallMode::Var => SemParamPassing::BorrowMut,
                        CallableCallMode::Once => SemParamPassing::Consume,
                    },
                    caller_visible_projection: capabilities.call == CallableCallMode::Var,
                },
            );
            if body.signature != signature {
                return Err(
                    "closure body signature differs from its receiver and source arguments"
                        .to_string(),
                );
            }
        }
        Ok(())
    }
}

fn source_ordinals<T: Ord>(
    sites: impl Iterator<Item = (CallableId, Option<(usize, usize)>, HirNodeId, T)>,
) -> std::collections::BTreeMap<T, usize> {
    let mut literals: Vec<_> = sites.collect();
    literals.sort_unstable();
    let mut last = None;
    let mut ordinal = 0;
    literals
        .into_iter()
        .map(|(owner, _, _, id)| {
            if last != Some(owner) {
                last = Some(owner);
                ordinal = 0;
            }
            ordinal += 1;
            (id, ordinal)
        })
        .collect()
}

impl SemModule {
    /// One-based source positions shared by linkage and debugger names.
    /// Nested bodies have their own sequences. Only a tie between synthetic
    /// expressions at the same span needs the HIR traversal order.
    #[must_use]
    pub fn closure_ordinals(&self) -> std::collections::BTreeMap<ClosureId, usize> {
        source_ordinals(self.closures.iter().map(|closure| {
            (
                closure.instance.enclosing,
                closure
                    .origin
                    .as_ref()
                    .map(|site| (site.span.start, site.span.end)),
                closure.instance.literal,
                closure.id,
            )
        }))
    }

    fn enclosing_symbol(&self, enclosing: CallableId) -> String {
        let mut owner = &self.callables[enclosing.0 as usize];
        if let CallableInstance::DirectBody { entry } = owner.instance {
            owner = &self.callables[entry.0 as usize];
        }
        match &owner.instance {
            CallableInstance::Generic(key) => {
                let template = self
                    .generic_templates
                    .iter()
                    .find(|t| t.id == key.template)
                    .expect("admitted generic owner has a template");
                hew_hir::monomorph::function_monomorph_symbol(&template.symbol, &key.type_args)
            }
            CallableInstance::ActorMember { .. }
            | CallableInstance::ActorSupervisorIntercept { .. }
            | CallableInstance::ActorInterceptEntry { .. } => {
                let SemCallableKind::HewActor(actor) = owner.kind else {
                    unreachable!()
                };
                let actor = &self.actors[actor.0 as usize];
                let path = hew_hir::symbol::declaration_symbol(&self.defs, owner.declaration);
                let mut args = vec![actor.handle_ty.clone()];
                args.extend_from_slice(&actor.lambda_args);
                args.extend_from_slice(&actor.interceptor_chain);
                let suffix = match &owner.instance {
                    CallableInstance::ActorMember { type_args } => {
                        args.extend_from_slice(type_args);
                        String::new()
                    }
                    CallableInstance::ActorSupervisorIntercept { layer } => {
                        format!("$layer${layer}")
                    }
                    CallableInstance::ActorInterceptEntry { handler } => {
                        format!("$handler${handler}")
                    }
                    _ => unreachable!(),
                };
                hew_hir::monomorph::function_monomorph_symbol(
                    &format!("__hew_actor_{path}{suffix}"),
                    &args,
                )
            }
            CallableInstance::ActorConstruction { enclosing, .. } => {
                // A default expression can itself create a closure. The
                // construction callable's table index is local to this build.
                let positions = source_ordinals(self.functions.iter().filter_map(|f| {
                    let CallableInstance::ActorConstruction {
                        enclosing: parent,
                        site,
                    } = self.callables[f.callable.0 as usize].instance
                    else {
                        return None;
                    };
                    (parent == *enclosing).then_some((
                        parent,
                        Some((f.span.start, f.span.end)),
                        site,
                        f.callable,
                    ))
                }));
                format!(
                    "{}$construction${}",
                    self.enclosing_symbol(*enclosing),
                    positions[&owner.id]
                )
            }
            CallableInstance::SupervisorChild { supervisor, child } => {
                self.supervisor_owner(*supervisor, &format!("child_{child}"))
            }
            CallableInstance::SupervisorIntensity { supervisor, window } => {
                self.supervisor_owner(*supervisor, if *window { "window" } else { "restarts" })
            }
            CallableInstance::SupervisorSize {
                supervisor,
                child,
                maximum,
            } => self.supervisor_owner(
                *supervisor,
                &format!("child_{child}_{}", if *maximum { "max" } else { "count" }),
            ),
            CallableInstance::SupervisorBackoff { supervisor, child } => self.supervisor_owner(
                *supervisor,
                &child.map_or_else(|| "backoff".to_owned(), |c| format!("child_{c}_backoff")),
            ),
            CallableInstance::SupervisorStopBound { supervisor, child } => {
                self.supervisor_owner(*supervisor, &format!("child_{child}_stop"))
            }
            _ => owner.symbol.clone(),
        }
    }

    fn supervisor_owner(&self, supervisor: crate::SupervisorId, suffix: &str) -> String {
        let instance = &self.supervisors[supervisor.0 as usize];
        let path = hew_hir::symbol::declaration_symbol(&self.defs, instance.declaration);
        let mut args = vec![instance.handle_ty.clone()];
        args.extend_from_slice(&instance.interceptor_chain);
        hew_hir::monomorph::function_monomorph_symbol(
            &format!("__hew_supervisor_{path}${suffix}"),
            &args,
        )
    }

    /// An enclosing callable is always admitted before its lifted bodies.
    /// Name entries in that order so a nested literal extends its parent.
    pub(crate) fn name_lifted_entries(&mut self) {
        let ordinals = self.closure_ordinals();
        let members = source_ordinals(self.functions.iter().filter_map(|function| {
            let CallableInstance::SupervisorMember {
                enclosing, site, ..
            } = self.callables[function.callable.0 as usize].instance
            else {
                return None;
            };
            Some((
                enclosing,
                Some((function.span.start, function.span.end)),
                site,
                function.callable,
            ))
        }));
        if ordinals.is_empty() && members.is_empty() {
            return;
        }
        for index in 0..self.callables.len() {
            let callable = &self.callables[index];
            let name = match callable.instance {
                CallableInstance::Closure(id) => {
                    let closure = &self.closures[id.0 as usize];
                    let base = self.enclosing_symbol(closure.instance.enclosing);
                    let name = format!("{base}$closure${}", ordinals[&id]);
                    let entry = closure
                        .entries
                        .iter()
                        .find(|entry| entry.body == callable.id)
                        .expect("a lifted closure belongs to its environment");
                    match entry.specialization {
                        Some(id) => {
                            name + &hew_hir::monomorph::mangle(
                                "",
                                &self.callable_specializations[id.0 as usize],
                            )
                        }
                        None => name,
                    }
                }
                CallableInstance::SupervisorMember { enclosing, .. } => {
                    let Some(ordinal) = members.get(&callable.id) else {
                        continue;
                    };
                    format!("{}$start${ordinal}", self.enclosing_symbol(enclosing))
                }
                _ => continue,
            };
            self.callables[index].symbol = name;
        }
        for function in &mut self.functions {
            let callable = &self.callables[function.callable.0 as usize];
            if matches!(
                callable.instance,
                CallableInstance::Closure(_) | CallableInstance::SupervisorMember { .. }
            ) {
                function.name.clone_from(&callable.symbol);
            }
        }
    }

    /// Resolve a closure only when its identity agrees with its table position.
    #[must_use]
    pub fn closure(&self, id: ClosureId) -> Option<&SemClosure> {
        self.closures
            .get(usize::try_from(id.0).ok()?)
            .filter(|closure| closure.id == id)
    }
}

/// Read the exact yield and return types of a checked generator value.
#[must_use]
pub fn generator_parts(ty: &ResolvedTy) -> Option<(&ResolvedTy, &ResolvedTy)> {
    ty.generator_parts()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{FunctionSourceOrigin, SemCallConv, SemCallable};
    use hew_types::{DefId, TypeFactContext, TypeFactService};

    fn private_counter() -> SemModule {
        let ty = ResolvedTy::Closure {
            params: vec![],
            ret: Box::new(ResolvedTy::I64),
            captures: vec![ResolvedTy::I64],
            capabilities: CallableCapabilities {
                send: false,
                wait: hew_types::CallableWait::Omitted,
                call: CallableCallMode::Var,
                clone: true,
            },
        };
        let parent = SemCallable {
            id: CallableId(0),
            function: hew_hir::ItemId(0),
            declaration: DefId::for_test("counter"),
            instance: CallableInstance::Monomorphic,
            symbol: "counter".to_string(),
            source_origin: FunctionSourceOrigin::Unknown,
            signature: SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: vec![],
                return_ty: ResolvedTy::Unit,
            },
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        };
        let body = SemCallable {
            id: CallableId(1),
            instance: CallableInstance::Closure(ClosureId(0)),
            symbol: "counter_closure".to_string(),
            kind: SemCallableKind::HewClosure,
            signature: SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: vec![SemAbiParam {
                    ty: ty.clone(),
                    passing: SemParamPassing::BorrowMut,
                    caller_visible_projection: true,
                }],
                return_ty: ResolvedTy::I64,
            },
            ..parent.clone()
        };
        let mut service = TypeFactService::new(TypeFactContext::default(), TypeFactTable::new());
        for required in [&ResolvedTy::I64, &ResolvedTy::Unit, &ty] {
            service.require(required).unwrap();
        }
        let mut module = SemModule {
            debug: crate::SemDebugFacts::default(),
            regex_patterns: Vec::new(),
            actors: Vec::new(),
            supervisors: Vec::new(),
            callables: vec![parent, body],
            closures: vec![SemClosure {
                generator_type: None,
                origin: None,
                id: ClosureId(0),
                instance: ClosureInstanceKey {
                    enclosing: CallableId(0),
                    literal: HirNodeId(7),
                },
                entries: vec![SemClosureEntry {
                    body: CallableId(1),
                    specialization: None,
                }],
                ty,
                fields: vec![SemCaptureField {
                    binding: BindingId(4),
                    ty: ResolvedTy::I64,
                    access: ClosureCaptureAccess::Var,
                    consumption: ClosureCaptureConsumption::Retained,
                }],
            }],
            type_facts: service.rows().clone(),
            ..SemModule::default()
        };
        module.release_effects = module.derive_release_effects();
        module
    }

    #[test]
    fn environment_contract_rejects_wrong_receiver_capture_and_identity() {
        let module = private_counter();
        assert!(
            crate::verify_module(&module).is_empty(),
            "{:?}",
            crate::verify_module(&module)
        );
        let mut wrong_generator = module.clone();
        wrong_generator.closures[0].generator_type = Some(ResolvedTy::I64);
        assert!(wrong_generator.closures[0]
            .validate(&wrong_generator)
            .is_err_and(|message| message == "generator producer contract has no generator type"));
        let mut wrong_receiver = module.clone();
        wrong_receiver.callables[1].signature.params[0].passing = SemParamPassing::Borrow;
        assert!(!crate::verify_module(&wrong_receiver).is_empty());
        let mut wrong_field = module.clone();
        wrong_field.closures[0].fields[0].ty = ResolvedTy::String;
        assert!(!crate::verify_module(&wrong_field).is_empty());
        let mut wrong_parent = module;
        wrong_parent.closures[0].instance.enclosing = CallableId(1);
        assert!(!crate::verify_module(&wrong_parent).is_empty());
    }

    #[test]
    fn environment_cannot_hide_consuming_access_behind_a_repeated_receiver() {
        let mut module = private_counter();
        module.closures[0].fields[0].consumption = ClosureCaptureConsumption::Consumed;
        assert!(module.closures[0]
            .validate(&module)
            .unwrap_err()
            .contains("capture effects"));
    }

    #[test]
    fn callable_coercions_forget_but_never_invent_capabilities() {
        let mut service = TypeFactService::new(TypeFactContext::default(), TypeFactTable::new());
        let source = ResolvedTy::Function {
            params: vec![hew_types::CallableParameter::borrowed(ResolvedTy::I64)],
            ret: Box::new(ResolvedTy::I64),
            capabilities: CallableCapabilities::FUNCTION_ITEM,
        };
        let target = ResolvedTy::Function {
            params: vec![hew_types::CallableParameter::borrowed(ResolvedTy::I64)],
            ret: Box::new(ResolvedTy::I64),
            capabilities: CallableCapabilities {
                send: false,
                wait: hew_types::CallableWait::Omitted,
                call: CallableCallMode::Once,
                clone: false,
            },
        };
        service.require(&source).unwrap();
        service.require(&target).unwrap();
        assert!(verify_callable_coercion(&source, &target, service.rows()).is_ok());
        assert!(verify_callable_coercion(&target, &source, service.rows()).is_err());
        let mut local = source.clone();
        if let ResolvedTy::Function { capabilities, .. } = &mut local {
            capabilities.send = false;
        }
        service.require(&local).unwrap();
        assert!(verify_callable_coercion(&source, &local, service.rows()).is_ok());
        assert!(verify_callable_coercion(&local, &source, service.rows()).is_err());
        let mut suspending = source.clone();
        if let ResolvedTy::Function { capabilities, .. } = &mut suspending {
            capabilities.wait = hew_types::CallableWait::Suspends;
        }
        service.require(&suspending).unwrap();
        assert!(verify_callable_coercion(&source, &suspending, service.rows()).is_ok());
        assert!(verify_callable_coercion(&suspending, &source, service.rows()).is_err());
        let mut wrong_result = target;
        if let ResolvedTy::Function { ret, .. } = &mut wrong_result {
            **ret = ResolvedTy::String;
        }
        assert!(verify_callable_coercion(&source, &wrong_result, service.rows()).is_err());
    }
    /// A closure written without `send` over `captures`, and the same
    /// closure as a `send` callable.
    fn local_closure_and_send_target(captures: Vec<ResolvedTy>) -> (ResolvedTy, ResolvedTy) {
        let capabilities = CallableCapabilities {
            send: false,
            wait: hew_types::CallableWait::Omitted,
            call: CallableCallMode::Once,
            clone: false,
        };
        let source = ResolvedTy::Closure {
            params: vec![],
            ret: Box::new(ResolvedTy::I64),
            captures,
            capabilities,
        };
        let target = ResolvedTy::Function {
            params: vec![],
            ret: Box::new(ResolvedTy::I64),
            capabilities: CallableCapabilities {
                send: true,
                ..capabilities
            },
        };
        (source, target)
    }

    fn generator_of_i64() -> ResolvedTy {
        ResolvedTy::Generator {
            yields: Box::new(ResolvedTy::I64),
            returns: Box::new(ResolvedTy::Unit),
            producers: Vec::new(),
        }
    }

    /// The fact rows for a coercion of a closure over `captures`, with each
    /// capture's `Send` set as the checker proved it for the instance.
    fn rows_with_capture_send(
        source: &ResolvedTy,
        target: &ResolvedTy,
        captures: &[(ResolvedTy, bool)],
    ) -> TypeFactTable {
        let mut service = TypeFactService::new(TypeFactContext::default(), TypeFactTable::new());
        service.require(source).unwrap();
        service.require(target).unwrap();
        let mut rows = service.rows().clone();
        for (capture, send) in captures {
            rows.get_mut(&TypeInstanceKey(capture.clone()))
                .expect("a closure's captures have rows")
                .send = hew_types::SendFact::Known(*send);
        }
        rows
    }

    #[test]
    fn a_closure_over_a_local_capture_is_not_coerced_to_send() {
        let rc = ResolvedTy::named_builtin(hew_types::BuiltinType::Rc, vec![ResolvedTy::I64]);
        let (source, target) = local_closure_and_send_target(vec![rc.clone()]);
        let rows = rows_with_capture_send(&source, &target, &[(rc, false)]);
        assert!(verify_callable_coercion(&source, &target, &rows).is_err());
    }

    #[test]
    fn a_closure_over_a_capture_with_no_facts_is_not_coerced_to_send() {
        let generator = generator_of_i64();
        let (source, target) = local_closure_and_send_target(vec![generator.clone()]);
        let mut rows = rows_with_capture_send(&source, &target, &[(generator.clone(), true)]);
        rows.remove(&TypeInstanceKey(generator));
        assert!(verify_callable_coercion(&source, &target, &rows).is_err());
    }

    #[test]
    fn a_closure_over_a_send_generator_is_coerced_to_send() {
        let generator = generator_of_i64();
        let (source, target) = local_closure_and_send_target(vec![generator.clone()]);
        let rows = rows_with_capture_send(&source, &target, &[(generator, true)]);
        assert!(verify_callable_coercion(&source, &target, &rows).is_ok());
    }

    #[test]
    fn a_closure_over_a_send_closure_of_a_generator_is_coerced_to_send() {
        let generator = generator_of_i64();
        let (inner, _) = local_closure_and_send_target(vec![generator.clone()]);
        let (source, target) = local_closure_and_send_target(vec![inner.clone()]);
        let rows = rows_with_capture_send(
            &source,
            &target,
            &[(generator, true), (inner.clone(), true)],
        );
        assert!(verify_callable_coercion(&source, &target, &rows).is_ok());
        // The inner closure's own row decides, not its captures' rows.
        let rows = rows_with_capture_send(&source, &target, &[(inner, false)]);
        assert!(verify_callable_coercion(&source, &target, &rows).is_err());
    }

    fn counter_body(module: &SemModule) -> crate::SemFunction {
        use crate::{
            BlockArg, BlockId, BoundaryDecision, BoundaryOperand, Operand, PlaceDecl, PlaceId,
            PlaceOrigin, SemBlock, SemOp, SemOpKind, SemTerminator, ValueDef, ValueId,
        };
        let callable = &module.callables[1];
        let operation = |id, kind, results| SemOp {
            id: crate::OpId(id),
            kind,
            results,
            provenance: crate::Provenance::Synthesized,
        };
        crate::SemFunction {
            id: callable.function,
            callable: callable.id,
            declaration: callable.declaration,
            name: callable.symbol.clone(),
            source_origin: callable.source_origin.clone(),
            terminal_receiver: None,
            span: 0..0,
            params: vec![BlockArg {
                value: ValueId(0),
                ty: module.closures[0].ty.clone(),
                own: OwnKind::Guaranteed,
            }],
            return_ty: ResolvedTy::I64,
            entry: BlockId(0),
            bindings: vec![],
            places: vec![PlaceDecl {
                id: PlaceId(0),
                ty: ResolvedTy::I64,
                origin: PlaceOrigin::Capture {
                    environment: ValueId(0),
                    field: 0,
                },
            }],
            blocks: vec![SemBlock {
                terminator_provenance: crate::Provenance::Synthesized,
                id: BlockId(0),
                args: vec![],
                ops: vec![
                    operation(
                        0,
                        SemOpKind::LoadCopy { place: PlaceId(0) },
                        vec![ValueDef {
                            id: ValueId(1),
                            ty: ResolvedTy::I64,
                            own: OwnKind::None,
                        }],
                    ),
                    operation(
                        1,
                        SemOpKind::StoreAssign {
                            place: PlaceId(0),
                            value: Operand { value: ValueId(1) },
                        },
                        vec![],
                    ),
                ],
                terminator: SemTerminator::Return {
                    value: Some(BoundaryOperand {
                        operand: Operand { value: ValueId(1) },
                        decision: BoundaryDecision::Copy,
                    }),
                },
            }],
        }
    }

    #[test]
    fn private_capture_body_verifies_and_refuses_forged_access() {
        let mut module = private_counter();
        module.functions.push(counter_body(&module));
        assert!(
            crate::verify_module(&module).is_empty(),
            "{:?}",
            crate::verify_module(&module)
        );
        let mut wrong_owner = module.clone();
        wrong_owner.functions[0].places[0].origin = crate::PlaceOrigin::Capture {
            environment: crate::ValueId(1),
            field: 0,
        };
        assert!(!crate::verify_module(&wrong_owner).is_empty());
        let mut immutable = module.clone();
        immutable.closures[0].fields[0].access = ClosureCaptureAccess::Read;
        assert!(crate::verify_module(&immutable)
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}").contains("private mutable access")));
        // A mutation may take a private mutable capture only to
        // re-initialize it before the body exits.
        let mut restored = module.clone();
        restored.functions[0].blocks[0].ops[0].kind = crate::SemOpKind::LoadTake {
            place: crate::PlaceId(0),
        };
        restored.functions[0].blocks[0].ops[1].kind = crate::SemOpKind::StoreInit {
            place: crate::PlaceId(0),
            value: crate::Operand {
                value: crate::ValueId(1),
            },
        };
        assert!(
            crate::verify_module(&restored).is_empty(),
            "{:?}",
            crate::verify_module(&restored)
        );
        let mut abandoned = restored.clone();
        abandoned.functions[0].blocks[0].ops.truncate(1);
        assert!(crate::verify_module(&abandoned).iter().any(|diagnostic| {
            format!("{diagnostic:?}").contains("capture field is not re-initialized at this exit")
        }));
        let mut snapshot = restored;
        snapshot.closures[0].fields[0].access = ClosureCaptureAccess::Read;
        assert!(crate::verify_module(&snapshot).iter().any(|diagnostic| {
            format!("{diagnostic:?}").contains("call-once body or private mutable access")
        }));
    }

    fn drop_callable(id: u32, value: u32) -> crate::SemOp {
        crate::SemOp {
            id: crate::OpId(id),
            kind: crate::SemOpKind::DestroyValue {
                value: crate::Operand {
                    value: crate::ValueId(value),
                },
            },
            results: vec![],
            provenance: crate::Provenance::Synthesized,
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one hand-built module: the indirect call, its cleanup dispatch and both exits"
    )]
    fn indirect_counter_module() -> SemModule {
        use crate::{
            BlockArg, BlockId, BoundaryDecision, BoundaryOperand, CallResult, CallUnwind, Edge,
            Operand, SemBlock, SemFunction, SemTerminator, ValueDef, ValueId,
        };
        let mut module = private_counter();
        let callee_ty = module.closures[0].ty.clone();
        let signature = callable_value_signature(&callee_ty, &module.type_facts).unwrap();
        module.callables[0].signature.return_ty = ResolvedTy::I64;
        module.functions.push(SemFunction {
            id: module.callables[0].function,
            callable: CallableId(0),
            declaration: module.callables[0].declaration,
            name: "counter".into(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![],
            return_ty: ResolvedTy::I64,
            entry: BlockId(0),
            places: vec![],
            bindings: vec![],
            blocks: vec![
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(0),
                    args: vec![],
                    ops: vec![
                        crate::SemOp {
                            id: crate::OpId(0),
                            kind: crate::SemOpKind::ConstInteger(10),
                            results: vec![ValueDef {
                                id: ValueId(0),
                                ty: ResolvedTy::I64,
                                own: OwnKind::None,
                            }],
                            provenance: crate::Provenance::Synthesized,
                        },
                        crate::SemOp {
                            id: crate::OpId(1),
                            kind: crate::SemOpKind::ClosureMake {
                                closure: ClosureId(0),
                                fields: vec![Operand { value: ValueId(0) }],
                            },
                            results: vec![ValueDef {
                                id: ValueId(1),
                                ty: callee_ty,
                                own: OwnKind::Owned,
                            }],
                            provenance: crate::Provenance::Synthesized,
                        },
                    ],
                    terminator: SemTerminator::IndirectCall {
                        specialization: None,
                        id: crate::OpId(2),
                        targets: crate::CallableTargets::default(),
                        callee: BoundaryOperand {
                            operand: Operand { value: ValueId(1) },
                            decision: BoundaryDecision::BorrowMut,
                        },
                        signature,
                        args: vec![],
                        result: CallResult::Value(ValueDef {
                            id: ValueId(2),
                            ty: ResolvedTy::I64,
                            own: OwnKind::None,
                        }),
                        normal: Some(Edge {
                            target: BlockId(1),
                            args: vec![Operand { value: ValueId(2) }],
                        }),
                        unwind: CallUnwind::Cleanup(Edge {
                            target: BlockId(2),
                            args: vec![],
                        }),
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(1),
                    args: vec![BlockArg {
                        value: ValueId(3),
                        ty: ResolvedTy::I64,
                        own: OwnKind::None,
                    }],
                    ops: vec![drop_callable(3, 1)],
                    // A callable release can run a capture's `close`, so the
                    // normal exit dispatches on the release's outcome.
                    terminator: SemTerminator::CleanupDispatch {
                        normal: Edge {
                            target: BlockId(3),
                            args: vec![Operand { value: ValueId(3) }],
                        },
                        fault: Edge {
                            target: BlockId(4),
                            args: vec![],
                        },
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(2),
                    args: vec![],
                    ops: vec![drop_callable(4, 1)],
                    terminator: SemTerminator::ResumeUnwind { handback: None },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(3),
                    args: vec![BlockArg {
                        value: ValueId(4),
                        ty: ResolvedTy::I64,
                        own: OwnKind::None,
                    }],
                    ops: vec![],
                    terminator: SemTerminator::Return {
                        value: Some(BoundaryOperand {
                            operand: Operand { value: ValueId(4) },
                            decision: BoundaryDecision::Copy,
                        }),
                    },
                },
                SemBlock {
                    terminator_provenance: crate::Provenance::Synthesized,
                    id: BlockId(4),
                    args: vec![],
                    ops: vec![],
                    terminator: SemTerminator::ResumeUnwind { handback: None },
                },
            ],
        });
        module
    }

    #[test]
    fn indirect_call_checks_signature_and_receiver_permission() {
        use crate::{BoundaryDecision, CallUnwind, SemTerminator};
        let mut module = indirect_counter_module();
        assert!(
            crate::verify_module(&module).is_empty(),
            "{:?}",
            crate::verify_module(&module)
        );
        let mut missing_fault = module.clone();
        if let SemTerminator::IndirectCall { unwind, .. } =
            &mut missing_fault.functions[0].blocks[0].terminator
        {
            *unwind = CallUnwind::NotApplicable;
        }
        assert!(crate::verify_module(&missing_fault)
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}").contains("propagates the original fault")));
        let mut wrong_generator = module.clone();
        wrong_generator.closures[0].generator_type = Some(ResolvedTy::I64);
        assert!(wrong_generator.closures[0]
            .validate(&wrong_generator)
            .is_err_and(|message| message == "generator producer contract has no generator type"));
        let mut wrong_receiver = module.clone();
        if let SemTerminator::IndirectCall { callee, .. } =
            &mut wrong_receiver.functions[0].blocks[0].terminator
        {
            callee.decision = BoundaryDecision::Borrow;
        }
        assert!(crate::verify_module(&wrong_receiver)
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}").contains("invocation capability")));
        if let SemTerminator::IndirectCall { signature, .. } =
            &mut module.functions[0].blocks[0].terminator
        {
            signature.return_ty = ResolvedTy::Bool;
        }
        assert!(crate::verify_module(&module)
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}")
                .contains("exact callable type and signature")));
    }
}
