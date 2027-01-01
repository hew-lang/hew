//! Compile-time admission of host operations for selected execution profiles.
//!
//! The capability manifest owns the operation set. Checker call targets and
//! declaration identities own edges; spellings are used only for diagnostics.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::{BTreeSet, VecDeque};
use std::ops::Range;
use std::path::PathBuf;

use hew_parser::ast::Program;
use hew_types::check::cleanup_effects::CleanupTarget;
use hew_types::check::dispatch::CallTarget;
use hew_types::check::SpanKey;
use hew_types::env::TypeBindingId;
use hew_types::{
    CallableCandidate, DeclarationKind, DefId, IndirectCallCandidates, NominalId, ResolvedTy, Ty,
    TypeCheckOutput,
};

use crate::{
    diagnostics::StdlibSources, read_source, FrontendDiagnostic, FrontendOptions, HostAdmission,
    SourceSet,
};

type Operation = hew_types::HostOperation;

#[derive(Clone)]
struct CallEdge {
    span: SpanKey,
    target: CallTarget,
}

struct IterationCalls {
    calls: Vec<(DefId, Vec<Ty>)>,
    iterator: Ty,
}

type CallableNode = hew_types::check::effects::EffectBody;

/// A value origin resolved under its calling context. Aggregate fields and
/// closure captures retain that context when the value crosses another call.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum ResolvedValue {
    Declaration(DefId),
    Closure {
        span: SpanKey,
        captures: ResolvedContext,
    },
    Generator {
        body: CallableNode,
        captures: ResolvedContext,
    },
    Erasure {
        site: SpanKey,
        value: IndirectCallCandidates,
        captures: ResolvedContext,
    },
    Aggregate {
        span: SpanKey,
        captures: ResolvedContext,
    },
    Source {
        candidates: IndirectCallCandidates,
        captures: ResolvedContext,
    },
    /// A supplied declaration parameter during definition checking. Concrete
    /// callers resolve its existing checker demand before entering the body.
    Parameter(TypeBindingId),
    /// No call executes along this path, unlike an unresolved operand.
    EmptyIteration,
    Unknown,
}

#[derive(Clone, Debug, Default)]
struct CandidateEnv {
    values: HashMap<TypeBindingId, Vec<ResolvedValue>>,
    types: Vec<(hew_types::ParamHead, Ty)>,
}

impl CandidateEnv {
    fn new() -> Self {
        Self::default()
    }
}

impl std::ops::Deref for CandidateEnv {
    type Target = HashMap<TypeBindingId, Vec<ResolvedValue>>;
    fn deref(&self) -> &Self::Target {
        &self.values
    }
}
impl std::ops::DerefMut for CandidateEnv {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.values
    }
}
impl FromIterator<(TypeBindingId, Vec<ResolvedValue>)> for CandidateEnv {
    fn from_iter<T: IntoIterator<Item = (TypeBindingId, Vec<ResolvedValue>)>>(values: T) -> Self {
        Self {
            values: values.into_iter().collect(),
            types: Vec::new(),
        }
    }
}

/// Value and type substitutions belong to the same saved calling context.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct ResolvedContext {
    values: Vec<(TypeBindingId, Vec<ResolvedValue>)>,
    types: Vec<(hew_types::ParamHead, Ty)>,
}
/// How much of its callers' environments one root's walk keeps, counted in
/// value origins. Each further environment for the same instance of a body
/// counts as [`REVISIT_COST`] more.
///
/// A closure keeps the environment that made it, so a function that wraps its
/// callbacks on two paths doubles the environments of its callee, or the size
/// of one. Past the budget, a body is checked with unknown values, which
/// reaches no less than any of its callers' values.
const CONTEXT_BUDGET: usize = 1 << 16;
const REVISIT_COST: usize = 8;

impl ResolvedContext {
    /// How many value origins the context holds.
    fn origins(&self) -> usize {
        let mut size = 0;
        let mut pending = vec![self];
        while let Some(context) = pending.pop() {
            for value in context.values.iter().flat_map(|(_, values)| values) {
                size += 1;
                match value {
                    ResolvedValue::Closure { captures, .. }
                    | ResolvedValue::Aggregate { captures, .. }
                    | ResolvedValue::Erasure { captures, .. }
                    | ResolvedValue::Generator { captures, .. }
                    | ResolvedValue::Source { captures, .. } => pending.push(captures),
                    ResolvedValue::Declaration(_)
                    | ResolvedValue::Unknown
                    | ResolvedValue::EmptyIteration
                    | ResolvedValue::Parameter(_) => {}
                }
            }
        }
        size
    }

    fn env(&self) -> CandidateEnv {
        CandidateEnv {
            values: self.values.iter().cloned().collect(),
            types: self.types.clone(),
        }
    }
}

fn selected_call_target<'a>(output: &'a TypeCheckOutput, span: &SpanKey) -> Option<&'a CallTarget> {
    output
        .method_call_rewrites
        .get(span)
        .and_then(|rewrite| match rewrite {
            hew_types::MethodCallRewrite::RewriteToFunction { target, .. }
            | hew_types::MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. }
            | hew_types::MethodCallRewrite::StaticTraitDispatch { target, .. }
            | hew_types::MethodCallRewrite::BinderStaticCall(hew_types::BinderTraitCall {
                target,
                ..
            }) => Some(target),
            _ => None,
        })
        .or_else(|| output.direct_call_targets.get(span))
        .or_else(|| {
            output
                .dyn_trait_method_calls
                .get(span)
                .map(|call| &call.target)
        })
}

fn selected_call_declaration(output: &TypeCheckOutput, span: &SpanKey) -> Option<DefId> {
    selected_call_target(output, span).and_then(target_declaration)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Projection {
    Field(NominalId, u32),
    Element(usize),
    SequenceItem,
}
type CandidateVisit = (CallableCandidate, Vec<Projection>, ResolvedContext);

/// Whether a value erased into `target` can be a `released` trait object. The
/// type arguments of `released` may still be parameters, so only the traits
/// decide.
fn erases_into(target: &ResolvedTy, released: &Ty) -> bool {
    let (ResolvedTy::TraitObject { traits: target }, Ty::TraitObject { traits: released }) =
        (target, released)
    else {
        return true;
    };
    target.len() == released.len()
        && released
            .iter()
            .all(|bound| target.iter().any(|other| other.trait_id == bound.trait_id))
}

fn resolve_candidates(
    output: &TypeCheckOutput,
    candidates: &IndirectCallCandidates,
    env: &CandidateEnv,
) -> Vec<ResolvedValue> {
    let values = resolve_candidates_at(output, candidates, env, &[], false, 0, &mut Vec::new());
    if values.is_empty() {
        vec![ResolvedValue::Unknown]
    } else {
        values
    }
}

fn resolve_candidates_at(
    output: &TypeCheckOutput,
    candidates: &IndirectCallCandidates,
    env: &CandidateEnv,
    projections: &[Projection],
    nominal_only: bool,
    depth: usize,
    seen: &mut Vec<CandidateVisit>,
) -> Vec<ResolvedValue> {
    if depth > 128 {
        return vec![ResolvedValue::Unknown];
    }
    let mut values = Vec::new();
    if candidates.may_be_unknown {
        values.push(ResolvedValue::Unknown);
    }
    for candidate in &candidates.known {
        for value in resolve_candidate_at(
            output,
            candidate,
            env,
            projections,
            nominal_only,
            depth + 1,
            seen,
        ) {
            if !values.contains(&value) {
                values.push(value);
            }
        }
    }
    values
}

fn project_values(
    output: &TypeCheckOutput,
    values: &[ResolvedValue],
    projections: &[Projection],
    nominal_only: bool,
    depth: usize,
    seen: &mut Vec<CandidateVisit>,
) -> Vec<ResolvedValue> {
    let mut projected = Vec::new();
    for value in values {
        let next = match value {
            ResolvedValue::Erasure {
                value, captures, ..
            } if !projections.is_empty() => resolve_candidates_at(
                output,
                value,
                &captures.env(),
                projections,
                nominal_only,
                depth + 1,
                seen,
            ),
            ResolvedValue::Source {
                candidates,
                captures,
            } => resolve_candidates_at(
                output,
                candidates,
                &captures.env(),
                projections,
                nominal_only,
                depth + 1,
                seen,
            ),
            ResolvedValue::Aggregate { span, captures } if !projections.is_empty() => {
                let (selected, rest) = projections.split_last().expect("nonempty projections");
                output
                    .aggregate_field_candidates
                    .get(span)
                    .and_then(|fields| {
                        fields
                            .iter()
                            .find(|field| Projection::Field(field.owner, field.index) == *selected)
                    })
                    .map_or_else(
                        || vec![ResolvedValue::Unknown],
                        |field| {
                            resolve_candidates_at(
                                output,
                                &field.candidates,
                                &captures.env(),
                                rest,
                                nominal_only,
                                depth + 1,
                                seen,
                            )
                        },
                    )
            }
            ResolvedValue::Parameter(_) => vec![value.clone()],
            value if projections.is_empty() => vec![value.clone()],
            _ => vec![ResolvedValue::Unknown],
        };
        for value in next {
            if !projected.contains(&value) {
                projected.push(value);
            }
        }
    }
    projected
}

fn receiver_actual<'a>(
    output: &'a TypeCheckOutput,
    site: &SpanKey,
) -> Option<&'a IndirectCallCandidates> {
    output
        .callable_argument_flows
        .get(site)
        .and_then(|flows| flows.first())
        .map(|flow| &flow.candidates)
        .or_else(|| {
            output
                .generic_trait_call_arguments
                .get(site)
                .and_then(|actuals| actuals.iter().find(|actual| actual.slot == 0))
                .map(|actual| &actual.candidates)
        })
}

#[expect(
    clippy::too_many_lines,
    reason = "project each checker-owned value-origin variant"
)]
fn resolve_candidate_at(
    output: &TypeCheckOutput,
    candidate: &CallableCandidate,
    env: &CandidateEnv,
    projections: &[Projection],
    nominal_only: bool,
    depth: usize,
    seen: &mut Vec<CandidateVisit>,
) -> Vec<ResolvedValue> {
    if depth > 128 {
        return vec![ResolvedValue::Unknown];
    }
    let visit = (candidate.clone(), projections.to_vec(), env_key(env));
    if let Some(cycle) = seen.iter().position(|active| active == &visit) {
        // A loop recurrence contributes no additional origin beyond its entry
        // and replacement edges. An expansion without a concrete origin is
        // still unknown at the invocation boundary.
        return if seen[cycle..]
            .iter()
            .any(|(candidate, _, _)| matches!(candidate, CallableCandidate::LoopInput { .. }))
        {
            Vec::new()
        } else {
            vec![ResolvedValue::Unknown]
        };
    }
    seen.push(visit);
    let values = match candidate {
        CallableCandidate::Erasure { site, value } => project_values(
            output,
            &[ResolvedValue::Erasure {
                site: site.clone(),
                value: (**value).clone(),
                captures: env_key(env),
            }],
            projections,
            nominal_only,
            depth + 1,
            seen,
        ),
        CallableCandidate::GeneratorBlock(span) if projections.is_empty() => {
            vec![ResolvedValue::Generator {
                body: CallableNode::GeneratorBlock(span.clone()),
                captures: env_key(env),
            }]
        }
        CallableCandidate::Declaration(id) if projections.is_empty() => {
            vec![ResolvedValue::Declaration(*id)]
        }
        CallableCandidate::Closure(span) if projections.is_empty() => {
            vec![ResolvedValue::Closure {
                span: span.clone(),
                captures: env_key(env),
            }]
        }
        CallableCandidate::Formal(formal) => env.get(formal).map_or_else(
            || vec![ResolvedValue::Unknown],
            |values| project_values(output, values, projections, nominal_only, depth + 1, seen),
        ),
        CallableCandidate::LoopInput { site, binding } => output
            .loop_value_candidates
            .get(&(site.clone(), *binding))
            .map_or_else(
                || vec![ResolvedValue::Unknown],
                |candidates| {
                    resolve_candidates_at(
                        output,
                        candidates,
                        env,
                        projections,
                        nominal_only,
                        depth + 1,
                        seen,
                    )
                },
            ),
        CallableCandidate::Aggregate(span) => project_values(
            output,
            &[ResolvedValue::Aggregate {
                span: span.clone(),
                captures: env_key(env),
            }],
            projections,
            nominal_only,
            depth + 1,
            seen,
        ),
        // Writeback can change fields, but cannot change the receiver's type.
        CallableCandidate::CallWriteback(site) if nominal_only => receiver_actual(output, site)
            .map_or_else(
                || vec![ResolvedValue::Unknown],
                |candidates| {
                    resolve_candidates_at(
                        output,
                        candidates,
                        env,
                        projections,
                        nominal_only,
                        depth + 1,
                        seen,
                    )
                },
            ),
        CallableCandidate::CallWriteback(site) | CallableCandidate::CallResult(site) => {
            let mut callees = selected_call_declaration(output, site)
                .into_iter()
                .map(|callee| (callee, None))
                .collect::<Vec<_>>();
            let mut symbolic_receiver = Vec::new();
            if callees.is_empty() {
                if let Some(CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                }) = selected_call_target(output, site)
                {
                    let receiver = receiver_actual(output, site)
                        .map(|candidates| {
                            resolve_candidates_at(
                                output,
                                candidates,
                                env,
                                &[],
                                true,
                                depth + 1,
                                &mut Vec::new(),
                            )
                        })
                        .unwrap_or_default();
                    if !receiver.is_empty()
                        && receiver
                            .iter()
                            .all(|value| matches!(value, ResolvedValue::Parameter(_)))
                    {
                        symbolic_receiver.clone_from(&receiver);
                    }
                    let (trait_args, method_args) = trait_method_arguments(output, site, env);
                    for value in receiver {
                        let Some(receiver) = actual_type(output, &value)
                            .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
                        else {
                            continue;
                        };
                        if let Some((callee, arguments)) = selected_trait_call(
                            output,
                            &receiver,
                            (*declaring_trait, *method),
                            &trait_args,
                            &method_args,
                        ) {
                            let selected = (callee, Some(arguments));
                            if !callees.contains(&selected) {
                                callees.push(selected);
                            }
                        }
                    }
                }
            }
            let mut values = symbolic_receiver;
            if callees.is_empty() && values.is_empty() {
                values.push(ResolvedValue::Unknown);
            }
            for (callee, arguments) in callees {
                let mut next_env = callee_env(output, site, callee, env);
                if let Some(arguments) = arguments {
                    bind_type_context(
                        output,
                        &CallableNode::Declaration(callee),
                        &arguments,
                        &mut next_env,
                    );
                }
                if matches!(candidate, CallableCandidate::CallResult(_))
                    && output
                        .suspension_effects
                        .bodies
                        .contains_key(&CallableNode::Generator(callee))
                {
                    values.push(ResolvedValue::Generator {
                        body: CallableNode::Generator(callee),
                        captures: env_key(&next_env),
                    });
                    continue;
                }
                output.defs.require_checked_body(callee);
                let body = hew_types::check::effects::EffectBody::Declaration(callee);
                let returned = if matches!(candidate, CallableCandidate::CallWriteback(_)) {
                    output.callable_receiver_outputs.get(&body)
                } else {
                    output.callable_return_candidates.get(&body)
                };
                let next = returned.map_or_else(
                    || vec![ResolvedValue::Unknown],
                    |returned| {
                        resolve_candidates_at(
                            output,
                            returned,
                            &next_env,
                            projections,
                            nominal_only,
                            depth + 1,
                            seen,
                        )
                    },
                );
                for value in next {
                    if !values.contains(&value) {
                        values.push(value);
                    }
                }
            }
            values
        }
        CallableCandidate::SequenceItem(receiver) => {
            let mut path = projections.to_vec();
            path.push(Projection::SequenceItem);
            resolve_candidate_at(output, receiver, env, &path, nominal_only, depth + 1, seen)
        }
        CallableCandidate::Sequence(values) => {
            if let Some((Projection::SequenceItem, rest)) = projections.split_last() {
                if values.is_empty() {
                    vec![ResolvedValue::EmptyIteration]
                } else {
                    values
                        .iter()
                        .flat_map(|value| {
                            resolve_candidates_at(
                                output,
                                value,
                                env,
                                rest,
                                nominal_only,
                                depth + 1,
                                seen,
                            )
                        })
                        .collect()
                }
            } else if let Some((Projection::Element(index), rest)) = projections.split_last() {
                values.get(*index).map_or_else(
                    || vec![ResolvedValue::Unknown],
                    |value| {
                        resolve_candidates_at(
                            output,
                            value,
                            env,
                            rest,
                            nominal_only,
                            depth + 1,
                            seen,
                        )
                    },
                )
            } else {
                vec![ResolvedValue::Unknown]
            }
        }
        CallableCandidate::Element { receiver, index } => {
            let mut path = projections.to_vec();
            path.push(Projection::Element(*index));
            resolve_candidate_at(output, receiver, env, &path, nominal_only, depth + 1, seen)
        }
        CallableCandidate::Field {
            receiver,
            owner,
            index,
        } => {
            let mut path = projections.to_vec();
            path.push(Projection::Field(*owner, *index));
            resolve_candidate_at(output, receiver, env, &path, nominal_only, depth + 1, seen)
        }
        _ => vec![ResolvedValue::Unknown],
    };
    seen.pop();
    values
}

/// Forwarding a formal preserves its value, rather than nesting another
/// suspended substitution each time a recursive call crosses the boundary.
fn actual_values(
    candidates: &IndirectCallCandidates,
    caller_env: &CandidateEnv,
) -> Vec<ResolvedValue> {
    if !candidates.may_be_unknown {
        match candidates.known.as_slice() {
            [] => return Vec::new(),
            [CallableCandidate::Formal(formal)] => {
                return caller_env
                    .get(formal)
                    .cloned()
                    .unwrap_or_else(|| vec![ResolvedValue::Unknown]);
            }
            _ => {}
        }
    }
    vec![ResolvedValue::Source {
        candidates: candidates.clone(),
        captures: env_key(caller_env),
    }]
}

fn callee_env(
    output: &TypeCheckOutput,
    span: &SpanKey,
    callee: DefId,
    caller_env: &CandidateEnv,
) -> CandidateEnv {
    let mut env = callee_value_env(output, span, callee, caller_env);
    env.types.clone_from(&caller_env.types);
    let substitutions: HashMap<_, _> = caller_env.types.iter().cloned().collect();
    let args: Vec<_> = output
        .call_type_args
        .get(span)
        .into_iter()
        .flatten()
        .map(|ty| output.instantiate_type(ty, &substitutions))
        .collect();
    bind_type_context(output, &CallableNode::Declaration(callee), &args, &mut env);
    env
}

fn bind_type_context(
    output: &TypeCheckOutput,
    body: &CallableNode,
    args: &[Ty],
    env: &mut CandidateEnv,
) {
    for (parameter, argument) in body_parameters(output, body).into_iter().zip(args) {
        env.types.retain(|(existing, _)| *existing != parameter);
        env.types.push((parameter, argument.clone()));
    }
    env.types.sort_by_key(|(parameter, _)| parameter.id);
}

fn closure_env(
    output: &TypeCheckOutput,
    call: &SpanKey,
    closure: &SpanKey,
    captures: &ResolvedContext,
    caller_env: &CandidateEnv,
) -> CandidateEnv {
    let mut env = captures.env();
    if let Some(formals) = output
        .callable_formals
        .get(&CallableNode::Closure(closure.clone()))
    {
        for actual in output
            .generic_trait_call_arguments
            .get(call)
            .into_iter()
            .flatten()
        {
            if let Some(formal) = formals.get(actual.slot) {
                env.insert(*formal, actual_values(&actual.candidates, caller_env));
            }
        }
    }
    env
}

fn callee_value_env(
    output: &TypeCheckOutput,
    span: &SpanKey,
    callee: DefId,
    caller_env: &CandidateEnv,
) -> CandidateEnv {
    let direct: CandidateEnv = output
        .callable_argument_flows
        .get(span)
        .into_iter()
        .flatten()
        .filter(|flow| flow.callee == callee)
        .map(|flow| (flow.formal, actual_values(&flow.candidates, caller_env)))
        .collect();
    if !direct.is_empty() {
        return direct;
    }
    let Some(actuals) = output.generic_trait_call_arguments.get(span) else {
        return CandidateEnv::new();
    };
    let Some(formals) = output
        .callable_formals
        .get(&hew_types::check::effects::EffectBody::Declaration(callee))
    else {
        return CandidateEnv::new();
    };
    actuals
        .iter()
        .filter_map(|actual| {
            Some((
                *formals.get(actual.slot)?,
                actual_values(&actual.candidates, caller_env),
            ))
        })
        .collect()
}

fn actor_callee_env(
    output: &TypeCheckOutput,
    span: &SpanKey,
    callee: DefId,
    caller_env: &CandidateEnv,
) -> CandidateEnv {
    let mut env = callee_env(output, span, callee, caller_env);
    let actor = if output.defs.kind(callee) == DeclarationKind::Actor {
        Some(callee)
    } else {
        output
            .defs
            .owner(callee)
            .filter(|id| output.defs.kind(*id) == DeclarationKind::Actor)
    };
    let Some(actor) = actor else {
        return env;
    };
    for (binding, (owner, index)) in &output.suspension_effects.actor_fields {
        if owner.declaration() != actor {
            continue;
        }
        let value = if output.defs.kind(callee) == DeclarationKind::Actor {
            output
                .aggregate_field_candidates
                .get(span)
                .and_then(|fields| {
                    fields
                        .iter()
                        .find(|field| field.owner == *owner && field.index == *index)
                })
                .map_or_else(
                    || vec![ResolvedValue::Unknown],
                    |field| actual_values(&field.candidates, caller_env),
                )
        } else {
            caller_env
                .get(binding)
                .cloned()
                .unwrap_or_else(|| vec![ResolvedValue::Unknown])
        };
        env.insert(*binding, value);
    }
    env
}

fn body_parameters(output: &TypeCheckOutput, body: &CallableNode) -> Vec<hew_types::ParamHead> {
    match body {
        CallableNode::Declaration(id) | CallableNode::Generator(id) => output
            .fn_sigs
            .get(id)
            .map(|sig| sig.type_params.clone())
            .or_else(|| {
                output
                    .type_defs
                    .get(&NominalId::of_declaration(*id))
                    .map(|definition| definition.type_params.clone())
            })
            .unwrap_or_default(),
        CallableNode::Closure(span) => match output.expr_types.get(span) {
            Some(Ty::GenericCallable { parameters, .. }) => parameters
                .iter()
                .map(|parameter| parameter.parameter)
                .collect(),
            _ => Vec::new(),
        },
        CallableNode::GeneratorBlock(_) => Vec::new(),
    }
}

/// Interpret an uninstantiated declaration with its own symbolic inputs. The
/// checker tables retain the same demands for every concrete call/construction.
fn definition_env(output: &TypeCheckOutput, root: DefId) -> CandidateEnv {
    let body = CallableNode::Declaration(root);
    let mut env = CandidateEnv::new();
    for parameter in body_parameters(output, &body) {
        env.types.push((parameter, Ty::param(parameter)));
    }
    for formal in output.callable_formals.get(&body).into_iter().flatten() {
        env.insert(*formal, vec![ResolvedValue::Parameter(*formal)]);
    }
    for (binding, (owner, _)) in &output.suspension_effects.actor_fields {
        if owner.declaration() == root {
            env.insert(*binding, vec![ResolvedValue::Parameter(*binding)]);
        }
    }
    env.types.sort_by_key(|(parameter, _)| parameter.id);
    env
}

/// Only a declaration-owned, still unbound parameter is an obligation. Erased
/// generators, opaque callables and other unknown concrete types remain errors.
fn unbound_parameter(ty: &Ty, substitutions: &HashMap<hew_types::ParamHead, Ty>) -> bool {
    match ty {
        Ty::Named {
            head: hew_types::TypeHead::Param(parameter),
            args,
        } if args.is_empty() => substitutions
            .get(parameter)
            .is_some_and(|ty| *ty == Ty::param(*parameter)),
        Ty::AssocType { base, .. } => unbound_parameter(base, substitutions),
        _ => false,
    }
}

/// Whether `ty` is made of scalars, text and builtin collections alone, so that
/// no value of it holds a function.
fn is_plain_data(ty: &Ty) -> bool {
    use hew_types::BuiltinType;
    match ty {
        Ty::Tuple(parts) => parts.iter().all(is_plain_data),
        Ty::Array(element, _) => is_plain_data(element),
        Ty::Named { head, args } => {
            matches!(
                head.builtin(),
                Some(
                    BuiltinType::Vec
                        | BuiltinType::HashMap
                        | BuiltinType::HashSet
                        | BuiltinType::Option
                        | BuiltinType::Result
                )
            ) && args.iter().all(is_plain_data)
        }
        Ty::String | Ty::Bytes => true,
        _ => ty.is_primitive(),
    }
}

fn is_parameter(ty: &Ty) -> bool {
    matches!(ty, Ty::Named { head, .. } if head.is_param())
}

fn is_projection(ty: &Ty) -> bool {
    matches!(ty, Ty::AssocType { .. })
}

/// The `close` of a resource, whatever its type arguments are.
fn declared_close(output: &TypeCheckOutput, ty: &Ty) -> Option<DefId> {
    let Ty::Named { head, .. } = ty else {
        return None;
    };
    output.resource_close.get(&head.nominal()?).copied()
}

/// Instantiate the ordinary loop protocol selected by the checker.
fn iteration_calls(
    output: &TypeCheckOutput,
    site: &SpanKey,
    iterable: &Ty,
    substitutions: &HashMap<hew_types::ParamHead, Ty>,
    env: &CandidateEnv,
) -> Option<IterationCalls> {
    let hew_types::CheckedForLoopKind::Iterator(plan) = &output.for_loop_plans.get(site)?.kind
    else {
        return None;
    };
    let select = |call: &hew_types::CheckedForMethod, receiver: &Ty| {
        let receiver = ResolvedTy::from_ty(receiver).ok()?;
        let trait_args = call
            .trait_args
            .iter()
            .map(|arg| output.instantiate_type(arg, substitutions))
            .collect::<Vec<_>>();
        match call.target {
            CallTarget::ImplMethod(method) => {
                let args = output
                    .type_fact_context
                    .implementation_arguments(method, &receiver, &trait_args)?
                    .iter()
                    .map(ResolvedTy::to_ty)
                    .collect();
                Some((method, args))
            }
            CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            } => selected_trait_call(
                output,
                &receiver,
                (declaring_trait, method),
                &trait_args,
                &[],
            ),
            _ => None,
        }
    };
    let mut calls = Vec::new();
    let iterator = if let Some(call) = &plan.into_iter {
        let (method, args) = select(call, iterable)?;
        let signature = output.fn_sigs.get(&method)?;
        let bindings = signature
            .type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        calls.push((method, args));
        output.instantiate_type(&signature.return_type, &bindings)
    } else {
        iterable.clone()
    };
    if let CallTarget::DynamicVtable { method, .. } = plan.next.target {
        let actuals = receiver_actual(output, site)?;
        for value in resolve_candidates(output, actuals, env) {
            if !matches!(value, ResolvedValue::Parameter(_)) {
                calls.push(selected_dynamic_call(output, &value, method)?);
            }
        }
    } else {
        calls.push(select(&plan.next, &iterator)?);
    }
    Some(IterationCalls { calls, iterator })
}

fn concrete_receivers(
    output: &TypeCheckOutput,
    candidates: &IndirectCallCandidates,
    env: &CandidateEnv,
) -> Vec<ResolvedTy> {
    let values = resolve_candidates_at(output, candidates, env, &[], true, 0, &mut Vec::new());
    let mut receivers = Vec::new();
    for value in values {
        if let Some(receiver) =
            actual_type(output, &value).and_then(|ty| ResolvedTy::from_ty(&ty).ok())
        {
            if !receivers.contains(&receiver) {
                receivers.push(receiver);
            }
        }
    }
    receivers
}

fn actual_type(output: &TypeCheckOutput, value: &ResolvedValue) -> Option<Ty> {
    let (ty, captures) = match value {
        ResolvedValue::Aggregate { span, captures } => (output.expr_types.get(span)?, captures),
        ResolvedValue::Erasure { site, captures, .. } => (
            &output.dyn_trait_coercions.get(site)?.concrete_type,
            captures,
        ),
        _ => return None,
    };
    Some(output.instantiate_type(ty, &captures.types.iter().cloned().collect()))
}

fn trait_method_arguments(
    output: &TypeCheckOutput,
    site: &SpanKey,
    env: &CandidateEnv,
) -> (Vec<Ty>, Vec<Ty>) {
    let substitutions = env.types.iter().cloned().collect();
    let trait_args = output
        .method_call_rewrites
        .get(site)
        .into_iter()
        .flat_map(|rewrite| match rewrite {
            hew_types::MethodCallRewrite::StaticTraitDispatch { trait_args, .. } => {
                trait_args.as_slice()
            }
            hew_types::MethodCallRewrite::BinderStaticCall(call) => call.trait_args.as_slice(),
            _ => &[],
        })
        .map(|ty| output.instantiate_type(ty, &substitutions))
        .collect();
    let method_args = output
        .call_type_args
        .get(site)
        .into_iter()
        .flatten()
        .map(|ty| output.instantiate_type(ty, &substitutions))
        .collect();
    (trait_args, method_args)
}

fn selected_trait_call(
    output: &TypeCheckOutput,
    receiver: &ResolvedTy,
    (declaring_trait, method): (DefId, DefId),
    trait_args: &[Ty],
    method_args: &[Ty],
) -> Option<(DefId, Vec<Ty>)> {
    let trait_args = trait_args
        .iter()
        .map(ResolvedTy::from_ty)
        .collect::<Result<Vec<_>, _>>()
        .ok()?;
    let selection = output.type_fact_context.select_trait_method(
        declaring_trait,
        method,
        receiver,
        &trait_args,
    )?;
    let arguments: Vec<_> = selection
        .impl_arguments
        .iter()
        .map(ResolvedTy::to_ty)
        .chain(method_args.iter().cloned())
        .collect();
    let signature = output.fn_sigs.get(&selection.declaration)?;
    (signature.type_params.len() == arguments.len()).then_some((selection.declaration, arguments))
}

fn selected_dynamic_call(
    output: &TypeCheckOutput,
    receiver: &ResolvedValue,
    method: DefId,
) -> Option<(DefId, Vec<Ty>)> {
    let ResolvedValue::Erasure { site, captures, .. } = receiver else {
        return None;
    };
    let coercion = output.dyn_trait_coercions.get(site)?;
    let slot = output
        .trait_object_layouts
        .get(&coercion.target)?
        .slots
        .iter()
        .find(|slot| slot.method == method)?;
    let substitutions = captures.types.iter().cloned().collect();
    let trait_args: Vec<_> = slot
        .trait_args
        .iter()
        .map(|ty| output.instantiate_type(ty, &substitutions))
        .collect();
    let receiver = ResolvedTy::from_ty(&actual_type(output, receiver)?).ok()?;
    selected_trait_call(
        output,
        &receiver,
        (slot.declaring_trait, method),
        &trait_args,
        &[],
    )
}

fn env_key(env: &CandidateEnv) -> ResolvedContext {
    let mut key = env
        .iter()
        .map(|(formal, values)| (*formal, values.clone()))
        .collect::<Vec<_>>();
    key.sort_by_key(|(formal, _)| formal.0);
    ResolvedContext {
        values: key,
        types: env.types.clone(),
    }
}

#[derive(Clone)]
struct SourceSite {
    span: Range<usize>,
    spelling: String,
}

fn refused_function(path: &str, admission: &HostAdmission) -> Option<&'static Operation> {
    let operations = if matches!(admission, HostAdmission::Generate) {
        hew_types::GENERATE_FUNCTION_REJECTIONS
    } else {
        hew_types::DETERMINISTIC_FUNCTION_REJECTIONS
    };
    operations.iter().find(|entry| entry.identity == path)
}

fn refused_endpoint(symbol: &str, admission: &HostAdmission) -> Option<&'static Operation> {
    let operations = if matches!(admission, HostAdmission::Generate) {
        hew_types::GENERATE_ENDPOINT_REJECTIONS
    } else {
        hew_types::DETERMINISTIC_ENDPOINT_REJECTIONS
    };
    operations.iter().find(|entry| entry.identity == symbol)
}

fn module_index(output: &TypeCheckOutput, id: DefId) -> Option<u32> {
    let module = output.defs.site(id)?.module()?;
    if Some(module) == output.defs.root_module() {
        return Some(0);
    }
    let path = output.defs.module_source(module)?;
    output.file_span_indices.path_index(path)
}

/// For each generic type on the way to a held type, the size of its largest
/// instance so far and how often it grew.
///
/// The checker refuses a type that holds ever larger instances of itself, but
/// not one that names them only in an argument that no member holds.
#[derive(Clone, Default)]
struct HeldGrowth(Vec<(NominalId, usize, usize)>);

/// How often a generic type may lead to a larger instance of itself before
/// the rest counts as having no exact form.
const MAX_HELD_GROWTH: usize = 4;

impl HeldGrowth {
    /// Record `ty`, and say whether its chain of larger instances has no end.
    fn endless(&mut self, output: &TypeCheckOutput, ty: &ResolvedTy) -> bool {
        let ResolvedTy::Named { head, args, .. } = ty else {
            return false;
        };
        let Some(id) = head.declaration(&output.defs).filter(|_| !args.is_empty()) else {
            return false;
        };
        let size = type_size(ty);
        match self.0.iter_mut().find(|(known, ..)| *known == id) {
            Some((_, largest, grew)) if size > *largest => {
                *largest = size;
                *grew += 1;
                *grew > MAX_HELD_GROWTH
            }
            Some(_) => false,
            None => {
                self.0.push((id, size, 0));
                false
            }
        }
    }
}

/// The bodies that run without a call in the source because a program handles
/// a value of some type: its operators, copies, conversions and rendering, and
/// a linear value's `#[on(abandon)]` hook.
///
/// They follow from the value's type, not from the places that run them, so an
/// implicit call the checker has no record of is still charged here. A method
/// runs only on a value that some reachable body built or received.
struct TypeBodies<'a> {
    output: &'a TypeCheckOutput,
    /// Whether a trait object stands for every type erased into it. Outside a
    /// confined boundary the body that erased the value is reachable itself.
    erased: bool,
    found: HashMap<ResolvedTy, Vec<TypeBody>>,
}

#[derive(Clone)]
struct TypeBody {
    method: DefId,
    args: Vec<Ty>,
    receiver: Option<ResolvedTy>,
}

impl TypeBodies<'_> {
    /// Add `ty` and the types it holds to `seen`, and return the bodies that
    /// the new ones run.
    fn handle(&mut self, ty: Option<ResolvedTy>, seen: &mut HashSet<ResolvedTy>) -> Vec<TypeBody> {
        let Some(ty) = ty else {
            return self.every_body();
        };
        let mut bodies = Vec::new();
        let mut pending = vec![(ty, HeldGrowth::default())];
        while let Some((ty, mut growth)) = pending.pop() {
            if seen.contains(&ty) {
                continue;
            }
            let mut components = Vec::new();
            if growth.endless(self.output, &ty) || !self.push_components(&ty, &mut components) {
                bodies.extend(self.every_body());
            }
            pending.extend(components.into_iter().map(|ty| (ty, growth.clone())));
            let output = self.output;
            bodies.extend(
                self.found
                    .entry(ty.clone())
                    .or_insert_with(|| Self::own_bodies(output, &ty))
                    .iter()
                    .cloned(),
            );
            seen.insert(ty);
        }
        bodies
    }

    /// What a type that has no exact form here may run.
    fn every_body(&self) -> Vec<TypeBody> {
        let methods = self.output.type_fact_context.implicitly_called_methods();
        methods
            .iter()
            .chain(self.output.linear_abandon.values())
            .map(|method| TypeBody {
                method: *method,
                args: Vec::new(),
                receiver: None,
            })
            .collect()
    }

    fn own_bodies(output: &TypeCheckOutput, ty: &ResolvedTy) -> Vec<TypeBody> {
        let facts = &output.type_fact_context;
        let hook = match ty.callable_body() {
            ResolvedTy::Named { head, .. } => head
                .declaration(&output.defs)
                .and_then(|id| output.linear_abandon.get(&id)),
            _ => None,
        };
        facts
            .implicitly_called_methods()
            .iter()
            .chain(hook)
            .filter_map(|method| {
                let args = facts.method_arguments_for(*method, ty)?;
                Some(TypeBody {
                    method: *method,
                    args: args.iter().map(ResolvedTy::to_ty).collect(),
                    receiver: Some(ty.clone()),
                })
            })
            .collect()
    }

    /// Add the types that `ty` holds to `pending`. `false` when one of them has
    /// no exact form.
    fn push_components(&self, ty: &ResolvedTy, pending: &mut Vec<ResolvedTy>) -> bool {
        let mut exact = true;
        let facts = &self.output.type_fact_context;
        // A declaration that lists what it holds may also have a type argument
        // that it doesn't hold. Only a handle has no list.
        let listed = match ty {
            ResolvedTy::Named { head, .. } if !head.is_actor() => head
                .declaration(&self.output.defs)
                .and_then(|id| facts.declarations().get(&id))
                .is_some_and(|declaration| {
                    declaration.builtin.is_none()
                        && !declaration.is_opaque
                        && !declaration.members.is_empty()
                }),
            _ => false,
        };
        if !listed {
            hew_types::type_facts::push_type_components(ty.callable_body(), pending);
        }
        match ty {
            ResolvedTy::Named { head, args, .. } if !head.is_actor() => {
                let Some(declaration) = head
                    .declaration(&self.output.defs)
                    .and_then(|id| facts.declarations().get(&id))
                else {
                    return true;
                };
                for member in &declaration.members {
                    match facts.instantiate_member(member, &declaration.type_params, args) {
                        Ok(member) => pending.push(member),
                        Err(_) => exact = false,
                    }
                }
            }
            ResolvedTy::TraitObject { .. } if self.erased => {
                let object = ty.to_ty();
                for coercion in self.output.dyn_trait_coercions.values() {
                    if erases_into(&coercion.target, &object) {
                        match ResolvedTy::from_ty(&coercion.concrete_type) {
                            Ok(concrete) => pending.push(concrete),
                            Err(_) => exact = false,
                        }
                    }
                }
            }
            _ => {}
        }
        exact
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "call graph construction joins the checker's complementary call ledgers"
)]
fn call_graph(
    output: &TypeCheckOutput,
    generating: bool,
    confined: bool,
    stdlib: &StdlibSources<'_>,
) -> HashMap<CallableNode, Vec<CallEdge>> {
    let owner_for = |span: &SpanKey| output.suspension_effects.call_owners.get(span).cloned();
    let mut edges: HashMap<CallableNode, Vec<CallEdge>> = HashMap::default();
    for (span, target) in &output.direct_call_targets {
        let owner = owner_for(span);
        if let Some(owner) = owner {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: target.clone(),
            });
        }
    }
    for (span, call) in &output.resolved_calls {
        if selected_call_target(output, span).is_some() {
            continue;
        }
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: call.target.clone(),
            });
        }
    }
    for (span, rewrite) in &output.method_call_rewrites {
        let target = match rewrite {
            hew_types::MethodCallRewrite::RewriteToFunction { target, .. }
            | hew_types::MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. }
            | hew_types::MethodCallRewrite::StaticTraitDispatch { target, .. }
            | hew_types::MethodCallRewrite::BinderStaticCall(hew_types::BinderTraitCall {
                target,
                ..
            }) => target.clone(),
            _ => continue,
        };
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target,
            });
        }
    }
    // A compiler callable has no body. Calling it through a value runs the
    // target selected where it was named.
    for (span, declaration) in &output.function_values {
        if output.defs.site(*declaration).is_some() {
            continue;
        }
        if let Some(target) = selected_call_target(output, span) {
            edges
                .entry(CallableNode::Declaration(*declaration))
                .or_default()
                .push(CallEdge {
                    span: span.clone(),
                    target: target.clone(),
                });
        }
    }
    // A callable that a builtin runs itself, such as the one passed to
    // `Vec.map`, has candidates but no selected target.
    let builtin_callbacks = output
        .method_call_rewrites
        .iter()
        .filter(|(_, rewrite)| {
            matches!(
                rewrite,
                hew_types::MethodCallRewrite::BuiltinVecHigherOrder { .. }
            )
        })
        .map(|(span, _)| span);
    for span in output
        .indirect_call_candidates
        .keys()
        .chain(builtin_callbacks)
    {
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: CallTarget::IndirectFunctionValue,
            });
        }
    }
    for (span, call) in &output.dyn_trait_method_calls {
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: call.target.clone(),
            });
        }
    }
    for (span, dispatch) in &output.actor_method_dispatch {
        let method = match dispatch {
            hew_types::check::ActorMethodKind::Ask { method, .. }
            | hew_types::check::ActorMethodKind::Message { method, .. }
            | hew_types::check::ActorMethodKind::StreamProducer(method, _) => *method,
        };
        if output.defs.kind(method) == DeclarationKind::RequestProtocol {
            continue;
        }
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: CallTarget::User(method),
            });
        }
    }
    for (span, delivery) in &output.actor_delivery_calls {
        if let hew_types::actor_delivery::ActorDeliveryCall::Resume { method, .. } = delivery {
            if let Some(owner) = owner_for(span) {
                edges.entry(owner).or_default().push(CallEdge {
                    span: span.clone(),
                    target: CallTarget::User(*method),
                });
            }
        }
    }
    for (span, target) in &output.direct_call_targets {
        if let CallTarget::DeclaredRuntime {
            actor_endpoints: Some(endpoints),
            ..
        } = target
        {
            if let Some(owner) = owner_for(span) {
                for endpoint in [&endpoints.data, &endpoints.close] {
                    edges.entry(owner.clone()).or_default().push(CallEdge {
                        span: span.clone(),
                        target: CallTarget::User(endpoint.handler),
                    });
                }
            }
        }
    }
    for (span, dispatch) in &output.user_comparison_dispatch {
        let (hew_types::check::UserComparisonDispatch::Eq { method }
        | hew_types::check::UserComparisonDispatch::Ordering { method }) = dispatch;
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: CallTarget::User(*method),
            });
        }
    }
    // A spawned actor runs its initializers, hooks and timed handlers by
    // itself. Its other handlers join the graph where a message is sent to
    // them, except in generators and confined code, which grant the whole
    // actor at its construction.
    let spawned_actor_runs =
        |callback| generating || confined || !output.called_actor_members.contains(&callback);
    for span in output.spawn_argument_slots.keys() {
        let Some((actor, _)) = output
            .expr_types
            .get(span)
            .and_then(Ty::actor_handle_identity)
        else {
            continue;
        };
        let actor = actor.id.declaration();
        if let Some(owner) = owner_for(span) {
            edges.entry(owner).or_default().push(CallEdge {
                span: span.clone(),
                target: CallTarget::User(actor),
            });
        }
        for (site, callback) in output.defs.declarations() {
            if output.defs.owner(callback) == Some(actor)
                && spawned_actor_runs(callback)
                && matches!(
                    site.kind(),
                    DeclarationKind::ActorInit
                        | DeclarationKind::ActorReceive
                        | DeclarationKind::ActorMethod
                        | DeclarationKind::SupervisorMethod
                )
            {
                edges
                    .entry(CallableNode::Declaration(actor))
                    .or_default()
                    .push(CallEdge {
                        span: span.clone(),
                        target: CallTarget::User(callback),
                    });
            }
        }
    }
    if confined {
        // An annotation also applies to exported or otherwise unconstructed
        // actors. Concrete construction contexts still arrive through spawn.
        for actor in &output.suspension_effects.confined {
            if output.defs.kind(*actor) != DeclarationKind::Actor {
                continue;
            }
            let Some(site) = output.defs.site(*actor) else {
                continue;
            };
            let Some(module) = module_index(output, *actor) else {
                continue;
            };
            let calls = edges.entry(CallableNode::Declaration(*actor)).or_default();
            for (site_kind, callback) in output.defs.declarations() {
                if output.defs.owner(callback) == Some(*actor)
                    && matches!(
                        site_kind.kind(),
                        DeclarationKind::ActorInit
                            | DeclarationKind::ActorReceive
                            | DeclarationKind::ActorMethod
                    )
                    && !calls
                        .iter()
                        .any(|call| target_declaration(&call.target) == Some(callback))
                {
                    calls.push(CallEdge {
                        span: SpanKey::in_module(&site.span(), module),
                        target: CallTarget::User(callback),
                    });
                }
            }
        }
        for (span, owner) in &output.suspension_effects.unresolved_calls {
            if matches!(
                output.method_call_rewrites.get(span),
                Some(hew_types::MethodCallRewrite::GeneratorNext { .. })
            ) {
                continue;
            }
            edges.entry(owner.clone()).or_default().push(CallEdge {
                span: span.clone(),
                target: CallTarget::IndirectFunctionValue,
            });
        }
        for (site, id) in output.defs.declarations() {
            let Some(declaration) = output
                .extern_contracts
                .declaration(id)
                .filter(|declaration| declaration.owns_endpoint)
            else {
                continue;
            };
            let Some(index) = module_index(output, id) else {
                continue;
            };
            let trusted_compiled_stdlib = declaration
                .declaring_module
                .as_deref()
                .is_some_and(|module| module.starts_with("std."))
                && output
                    .defs
                    .module(id)
                    .and_then(|module| output.defs.module_source(module))
                    .is_some_and(|source| stdlib.contains(source));
            edges
                .entry(CallableNode::Declaration(id))
                .or_default()
                .push(CallEdge {
                    span: SpanKey::in_module(&site.span(), index),
                    target: CallTarget::Extern {
                        declaration: id,
                        endpoint: declaration.symbol.clone(),
                        trusted_compiled_stdlib,
                    },
                });
        }
    }
    // Materialized defaults have distinct IDs but execute the declaring
    // trait's checked body. Join those IDs through the dispatch owner.
    for (name, owner, method) in output.dispatch.all_methods() {
        if output.defs.kind(method) != DeclarationKind::DefaultImplMethod {
            continue;
        }
        let hew_types::check::dispatch_table::MethodOwner::Trait(trait_id) = owner else {
            continue;
        };
        let Some(source) = output
            .defs
            .member_of_kind(trait_id, name, DeclarationKind::TraitMethod)
        else {
            continue;
        };
        let Some(site) = output.defs.site(source) else {
            continue;
        };
        let Some(module_idx) = module_index(output, source) else {
            continue;
        };
        edges
            .entry(CallableNode::Declaration(method))
            .or_default()
            .push(CallEdge {
                span: SpanKey::in_module(&site.span(), module_idx),
                target: CallTarget::User(source),
            });
    }
    for calls in edges.values_mut() {
        calls.sort_by_key(|call| (call.span.module_idx, call.span.start, call.span.end));
        calls.dedup_by(|left, right| left.span == right.span && left.target == right.target);
    }
    edges
}

fn source_path(program: &Program, output: &TypeCheckOutput, index: u32) -> Option<PathBuf> {
    let graph = program.module_graph.as_ref()?;
    let indices = &output.file_span_indices;
    graph
        .modules
        .values()
        .flat_map(|module| &module.source_paths)
        .find(|path| indices.path_index(path) == Some(index))
        .cloned()
}

fn site_for_call(
    program: &Program,
    output: &TypeCheckOutput,
    root_source: &str,
    root_label: &str,
    documents: &SourceSet,
    span: &SpanKey,
) -> Option<(SourceSite, std::sync::Arc<str>, String)> {
    let path = (span.module_idx != 0)
        .then(|| source_path(program, output, span.module_idx))
        .flatten();
    let (source, filename) = if let Some(path) = path {
        (
            read_source(documents, &path).ok()?,
            path.display().to_string(),
        )
    } else {
        (root_source.into(), root_label.to_string())
    };
    source.get(span.start..span.end)?;
    let mut display_start = span.start;
    while display_start > 0
        && (source.as_bytes()[display_start - 1].is_ascii_alphanumeric()
            || matches!(source.as_bytes()[display_start - 1], b'_' | b'.'))
    {
        display_start -= 1;
    }
    let text = source.get(display_start..span.end)?;
    let spelling = match text.split('(').next().map(str::trim) {
        Some("") | None => text,
        Some(name) => name,
    }
    .to_string();
    Some((
        SourceSite {
            span: display_start..span.end,
            spelling,
        },
        source,
        filename,
    ))
}

fn target_declaration(target: &CallTarget) -> Option<DefId> {
    match target {
        CallTarget::User(id) | CallTarget::ImplMethod(id) => Some(*id),
        CallTarget::DeclaredRuntime { declaration, .. } => Some(*declaration),
        _ => None,
    }
}

fn target_operation(
    output: &TypeCheckOutput,
    target: &CallTarget,
    stdlib: &StdlibSources<'_>,
    admission: &HostAdmission,
) -> Option<&'static Operation> {
    if let Some(declaration) = target_declaration(target) {
        if output
            .defs
            .module(declaration)
            .and_then(|module| output.defs.module_source(module))
            .is_some_and(|source| stdlib.contains(source))
        {
            if let Some(operation) = refused_function(output.defs.path(declaration), admission) {
                return Some(operation);
            }
        }
    }
    let symbol = match target {
        CallTarget::Extern { endpoint, .. } | CallTarget::Builtin { endpoint } => endpoint.as_str(),
        CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. } => {
            family.c_symbol()
        }
        _ => return None,
    };
    refused_endpoint(symbol, admission)
}

fn opaque_extern_diagnostic(
    output: &TypeCheckOutput,
    root: DefId,
    site: SourceSite,
    source: &str,
    filename: &str,
    admission: &HostAdmission,
) -> FrontendDiagnostic {
    let name = output.defs.name(root);
    let mut diagnostic = FrontendDiagnostic::coded_message_at(
        "E_DETERMINISTIC_HOST_OPERATION",
        format!(
            "`{name}` reaches user extern `{}`, whose host behaviour a deterministic entry cannot schedule",
            site.spelling
        ),
        site.span,
        source,
        filename,
    );
    if let crate::FrontendDiagnosticKind::Message(detail) = &mut diagnostic.kind {
        detail.help.push(match admission {
            HostAdmission::ProcessEntry => {
                "run without `--deterministic` or `HEW_DETERMINISTIC`, or remove the user extern call".to_string()
            }
            HostAdmission::Tests(_) => {
                format!("mark `{name}` `#[real_time]` or remove the user extern call")
            }
            HostAdmission::Generate => {
                "remove the user extern declaration from the generator".to_string()
            }
            HostAdmission::Off => unreachable!("admission has no selected roots when off"),
        });
    }
    diagnostic
}

fn selected_entries(output: &TypeCheckOutput, options: &FrontendOptions) -> Vec<DefId> {
    match &options.host_admission {
        HostAdmission::Off => Vec::new(),
        HostAdmission::Tests(selections) => selections
            .iter()
            .filter_map(|selection| {
                if options.test_entry_selections.is_empty() {
                    // Admission-only checks have no dispatcher selection.
                    output
                        .defs
                        .declaration(selection.with_module(output.defs.root_module()))
                } else {
                    // The checker publishes plans in discovery order and owns
                    // their resolved module, including directly tested std sources.
                    options
                        .test_entry_selections
                        .iter()
                        .position(|entry| entry == selection)
                        .and_then(|index| output.test_entry_plans.get(index))
                        .map(|plan| plan.entry)
                }
            })
            .collect(),
        HostAdmission::ProcessEntry | HostAdmission::Generate => output
            .defs
            .declarations()
            .find(|(site, id)| {
                site.module() == output.defs.root_module()
                    && site.kind() == DeclarationKind::Function
                    && output.defs.name(*id).as_str() == "main"
            })
            .map(|(_, id)| vec![id])
            .unwrap_or_default(),
    }
}

/// Apply source boundaries independently of the selected execution profile.
pub(super) fn check(
    program: &Program,
    output: &TypeCheckOutput,
    root_source: &str,
    root_label: &str,
    options: &FrontendOptions,
) -> Vec<FrontendDiagnostic> {
    let mut diagnostics = check_profile(program, output, root_source, root_label, options, false);
    if !output.suspension_effects.confined.is_empty() {
        diagnostics.extend(check_profile(
            program,
            output,
            root_source,
            root_label,
            options,
            true,
        ));
    }
    diagnostics
}

fn confined_roots(
    output: &TypeCheckOutput,
    graph: &HashMap<CallableNode, Vec<CallEdge>>,
    stdlib: &StdlibSources<'_>,
) -> Vec<DefId> {
    let incoming: HashSet<_> = graph
        .values()
        .flatten()
        .filter_map(|call| target_declaration(&call.target))
        .collect();
    // Effect bodies are a hash table; the walk below charges each refusal to
    // the first boundary that reaches it, so roots go in declaration order.
    let mut roots: Vec<DefId> = output
        .suspension_effects
        .bodies
        .keys()
        .filter_map(|body| {
            let CallableNode::Declaration(id) = body else {
                return None;
            };
            if !matches!(
                output.defs.kind(*id),
                DeclarationKind::Function | DeclarationKind::Actor
            ) || (incoming.contains(id) && output.defs.name(*id).as_str() != "main")
                || output
                    .defs
                    .module(*id)
                    .and_then(|module| output.defs.module_source(module))
                    .is_some_and(|source| stdlib.contains(source))
            {
                return None;
            }
            Some(*id)
        })
        .collect();
    roots.sort_unstable();
    roots
}

/// Trusted primitive summaries are owned by the runtime row or stdlib declaration.
/// A user declaration never adopts those summaries by reusing its linker symbol.
fn confined_primitive_refusal(
    output: &TypeCheckOutput,
    target: &CallTarget,
) -> Option<&'static str> {
    use hew_types::runtime_call::{RuntimeAuthority, RuntimeCallFamily};
    use hew_types::stdlib_authority::ExternRuntimeCapability;
    let authority = match target {
        CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. } => {
            Some(family.row().authority)
        }
        CallTarget::RuntimeCollection(_)
        | CallTarget::RecordConstructor(_)
        | CallTarget::NumericMath(_) => Some(RuntimeAuthority::Value),
        CallTarget::Extern {
            trusted_compiled_stdlib: false,
            ..
        } => return Some("an opaque user extern/raw escape"),
        CallTarget::Extern {
            declaration,
            endpoint,
            ..
        } => {
            let module = output
                .defs
                .module(*declaration)
                .map(|module| output.defs.module_path(module));
            module
                .and_then(|module| {
                    hew_types::stdlib_authority::authority()
                        .extern_runtime_capability(module, output.defs.name(*declaration).as_str())
                })
                .map(|capability| match capability {
                    ExternRuntimeCapability::Ambient | ExternRuntimeCapability::Metrics => {
                        RuntimeAuthority::Ambient
                    }
                    ExternRuntimeCapability::ResourceOperation => RuntimeAuthority::Service,
                    ExternRuntimeCapability::Value => RuntimeAuthority::Value,
                })
                .or_else(|| {
                    RuntimeCallFamily::from_c_symbol(endpoint).map(|family| family.row().authority)
                })
        }
        CallTarget::Builtin { endpoint } => RuntimeCallFamily::from_catalog_endpoint(endpoint)
            .or_else(|| RuntimeCallFamily::from_c_symbol(endpoint))
            .map(|family| family.row().authority)
            .or_else(|| hew_types::stdlib_catalog_identity::builtin_authority(endpoint)),
        CallTarget::Unsupported { .. } => return Some("an unsupported operation"),
        CallTarget::User(_)
        | CallTarget::ImplMethod(_)
        | CallTarget::DynamicVtable { .. }
        | CallTarget::StaticTraitMethod { .. }
        | CallTarget::IndirectFunctionValue
        | CallTarget::RangeAdapter(_) => return None,
    };
    match authority {
        Some(RuntimeAuthority::Ambient) => Some("ambient authority acquisition"),
        Some(RuntimeAuthority::Value | RuntimeAuthority::Service) => None,
        None => Some("an extern without a checked authority summary"),
    }
}

fn body_site(
    program: &Program,
    output: &TypeCheckOutput,
    root: DefId,
    source: &str,
    label: &str,
    options: &FrontendOptions,
) -> Option<(SourceSite, std::sync::Arc<str>, String)> {
    let site = output.defs.site(root)?;
    let (mut site, source, filename) = site_for_call(
        program,
        output,
        source,
        label,
        &options.documents,
        &SpanKey::in_module(&site.span(), module_index(output, root)?),
    )?;
    site.spelling = format!("implicit release in {}", output.defs.name(root));
    Some((site, source, filename))
}

/// `admission` is `None` at a confined boundary.
fn endless_type_diagnostic(
    output: &TypeCheckOutput,
    root: DefId,
    method: DefId,
    site: SourceSite,
    source: &std::sync::Arc<str>,
    filename: &str,
    admission: Option<&HostAdmission>,
) -> FrontendDiagnostic {
    let root = output.defs.name(root);
    let method = output.defs.name(method);
    let mut diagnostic = FrontendDiagnostic::coded_message_at(
        match admission {
            None => "E_CONFINED_INDIRECT_CALL",
            Some(HostAdmission::Generate) => "E_GENERATE_INDIRECT_CALL",
            Some(_) => "E_DETERMINISTIC_INDIRECT_CALL",
        },
        format!("`{root}` reaches `{method}`, which handles a larger type each time it runs, so its calls have no end"),
        site.span,
        source.clone(),
        filename,
    );
    if let crate::FrontendDiagnosticKind::Message(detail) = &mut diagnostic.kind {
        if matches!(admission, Some(HostAdmission::Tests(_))) {
            detail.help.push(format!("mark `{root}` `#[real_time]`"));
        }
        detail.help.push(format!(
            "give `{method}` only types of a fixed size to handle"
        ));
    }
    diagnostic
}

/// A release whose code the check can't name may reach anything.
fn unknown_release_diagnostic(
    output: &TypeCheckOutput,
    root: DefId,
    ty: &Ty,
    site: SourceSite,
    source: &std::sync::Arc<str>,
    filename: &str,
    generating: bool,
) -> FrontendDiagnostic {
    FrontendDiagnostic::coded_message_at(
        if generating {
            "E_GENERATE_INDIRECT_CALL"
        } else {
            "E_DETERMINISTIC_INDIRECT_CALL"
        },
        format!(
            "`{}` releases a value of type `{}`, and the code that releases it isn't known here",
            output.defs.name(root),
            ty.user_facing()
        ),
        site.span,
        source.clone(),
        filename,
    )
}

/// Whether `body` belongs to an actor.
fn in_actor(output: &TypeCheckOutput, body: &CallableNode) -> bool {
    let mut body = body;
    loop {
        match body {
            CallableNode::Declaration(id) | CallableNode::Generator(id) => {
                return matches!(
                    output.defs.kind(*id),
                    DeclarationKind::Actor
                        | DeclarationKind::ActorReceive
                        | DeclarationKind::ActorMethod
                        | DeclarationKind::SupervisorMethod
                );
            }
            CallableNode::Closure(span) | CallableNode::GeneratorBlock(span) => {
                match output.suspension_effects.call_owners.get(span) {
                    Some(owner) => body = owner,
                    None => return true,
                }
            }
        }
    }
}

fn confinement_diagnostic(
    path: &AdmissionPath,
    output: &TypeCheckOutput,
    root: DefId,
    site: SourceSite,
    source: &std::sync::Arc<str>,
    filename: &str,
    reason: &str,
) -> FrontendDiagnostic {
    let mut diagnostic = FrontendDiagnostic::coded_message_at(
        "E_CONFINED_AUTHORITY",
        format!(
            "confined `{}` reaches `{}`: {reason}; supply a narrow resource or service at construction",
            output.defs.name(root),
            site.spelling
        ),
        site.span,
        source.clone(),
        filename,
    );
    if let crate::FrontendDiagnosticKind::Message(detail) = &mut diagnostic.kind {
        detail.help.extend(path.type_body_help(output, root));
    }
    diagnostic
}

/// A fresh callback may invoke an enclosing higher-order function with
/// different arguments. Widen only within the current callback, retaining
/// the complete path so re-entering a callback cannot evade the cycle guard.
#[derive(Clone, Default)]
struct AdmissionPath {
    bodies: Vec<(CallableNode, Vec<Ty>)>,
    callback_start: usize,
    /// Whether the path passed a call that the source doesn't show. The values
    /// its methods work on have no call site to read their origins from.
    implicit: bool,
    /// For each generic method entered without a call in the source, the size
    /// of its largest arguments so far and how often they grew. Only a generic
    /// method can reach ever larger instances of itself.
    growth: Vec<(DefId, usize, usize)>,
    /// The last body entered through a value's type, for a diagnostic about a
    /// call the source doesn't show.
    type_body: Option<TypeBody>,
}

/// How often one path may enter a generic method at a larger type than before.
/// A type that grows with each call has no finite instance.
const MAX_TYPE_GROWTH: usize = 12;

/// How many larger instances all the paths from one root may enter. A method
/// that needs two of them doubles the paths at every step. Lowering makes at
/// most this many versions of a method too.
const MAX_GROWN_INSTANCES: usize = 1024;

/// The larger instances that one root's walk has entered.
#[derive(Default)]
struct GrownInstances(HashSet<(DefId, Vec<Ty>)>);

impl GrownInstances {
    /// Record on `path` that it enters `method` at `args`, and say whether the
    /// instances still have an end in sight.
    fn enter(&mut self, path: &mut AdmissionPath, method: DefId, args: &[Ty]) -> bool {
        if args.is_empty() {
            return true;
        }
        let size = args
            .iter()
            .map(|ty| ResolvedTy::from_ty(ty).map_or(1, |ty| type_size(&ty)))
            .sum();
        let Some((_, largest, grew)) = path.growth.iter_mut().find(|(known, ..)| *known == method)
        else {
            path.growth.push((method, size, 0));
            return true;
        };
        if size <= *largest {
            return true;
        }
        *largest = size;
        *grew += 1;
        if *grew > MAX_TYPE_GROWTH {
            return false;
        }
        let grown = (method, args.to_vec());
        self.0.contains(&grown) || self.0.len() < MAX_GROWN_INSTANCES && self.0.insert(grown)
    }
}

/// How many types `ty` is written with.
fn type_size(ty: &ResolvedTy) -> usize {
    let mut size = 0;
    let mut pending = vec![ty.clone()];
    while let Some(ty) = pending.pop() {
        size += 1;
        hew_types::type_facts::push_type_components(&ty, &mut pending);
    }
    size
}

impl AdmissionPath {
    /// The body's caller is unknown, so it starts a path of its own.
    fn entering_type_body(&self, body: &TypeBody) -> Self {
        Self {
            implicit: true,
            growth: self.growth.clone(),
            type_body: Some(body.clone()),
            ..Self::default()
        }
    }

    fn entering_implicit_call(&self) -> Self {
        Self {
            implicit: true,
            ..self.clone()
        }
    }

    fn type_body_help(&self, output: &TypeCheckOutput, root: DefId) -> Option<String> {
        let TypeBody {
            method, receiver, ..
        } = self.type_body.as_ref()?;
        let name = output.defs.name(*method);
        let name = name.as_str();
        let root = output.defs.name(root);
        let Some(receiver) = receiver else {
            return Some(format!(
                "Hew can call `{name}` without a call in the source"
            ));
        };
        let ty = receiver.user_facing();
        let operator = match name {
            "add" => "`+` on",
            "sub" | "neg" => "`-` on",
            "mul" | "mul_by" => "`*` on",
            "div" | "div_by" => "`/` on",
            "rem" => "`%` on",
            "clone" => "copying",
            "fmt" => "printing",
            "eq" | "ne" | "lt" | "le" | "gt" | "ge" | "cmp" => "comparing",
            "hash" => "hashing",
            "get" | "at" => "indexing",
            "next" | "into_iter" => "a `for` loop over",
            _ => "using",
        };
        let trigger = if output.linear_abandon.values().any(|hook| hook == method) {
            format!("abandoning a value of type `{ty}` runs its `{name}`")
        } else if name == "from" {
            format!("`?` can convert an error into `{ty}` with its `from`")
        } else {
            format!("{operator} a value of type `{ty}` runs its `{name}`")
        };
        Some(format!(
            "`{root}` handles a value of type `{ty}`, and {trigger}. This counts even if `{root}` never does it."
        ))
    }

    fn entering_callback(&self, target: &CallableNode) -> Self {
        let mut path = self.clone();
        if !self.bodies.iter().any(|(body, _)| body == target) {
            path.callback_start = self.bodies.len();
        }
        path
    }
}

/// A body to check: its caller's site, type arguments and value origins, the
/// path to it and the confined boundary it is charged to.
type Visit = (
    CallableNode,
    Option<(SourceSite, std::sync::Arc<str>, String)>,
    Vec<Ty>,
    CandidateEnv,
    AdmissionPath,
    Option<DefId>,
);

/// A call through a function value whose origin has no record, reached where
/// the source shows no call, or made by a builtin for its callback.
#[derive(Clone)]
struct UnknownCall {
    span: SpanKey,
    site: Option<(SourceSite, std::sync::Arc<str>, String)>,
    type_args: Vec<Ty>,
    env: CandidateEnv,
    path: AdmissionPath,
    boundary: Option<DefId>,
}

/// Every function value that a reached body makes, and the calls that may
/// reach any of them.
///
/// A program can't call a function that no reached body named: constants,
/// fields and foreign functions can't supply one. So a stored function needs
/// no record of the writes that stored it.
#[derive(Default)]
struct MadeFunctions {
    values: Vec<ResolvedValue>,
    seen: HashSet<ResolvedValue>,
    calls: Vec<UnknownCall>,
    seen_calls: HashSet<(SpanKey, Vec<Ty>, Option<DefId>)>,
}

impl MadeFunctions {
    /// The function that the expression at `span` names or writes, made in a
    /// body whose type arguments are `types`.
    fn value_at(
        output: &TypeCheckOutput,
        span: &SpanKey,
        types: &[(hew_types::ParamHead, Ty)],
    ) -> Option<ResolvedValue> {
        if let Some(id) = output.function_values.get(span) {
            return Some(ResolvedValue::Declaration(*id));
        }
        output
            .suspension_effects
            .bodies
            .contains_key(&CallableNode::Closure(span.clone()))
            .then(|| ResolvedValue::Closure {
                span: span.clone(),
                // A captured function is made somewhere too, so a call to it
                // from here is another unknown call. This also keeps the set
                // finite.
                captures: ResolvedContext {
                    values: Vec::new(),
                    types: types.to_vec(),
                },
            })
    }

    fn add_value(
        &mut self,
        output: &TypeCheckOutput,
        value: ResolvedValue,
        queue: &mut VecDeque<Visit>,
    ) {
        if !self.seen.insert(value.clone()) {
            return;
        }
        for call in &self.calls {
            queue.extend(call.reaching(output, &value));
        }
        self.values.push(value);
    }

    fn add_call(
        &mut self,
        output: &TypeCheckOutput,
        mut call: UnknownCall,
        queue: &mut VecDeque<Visit>,
    ) {
        // One record stands for the call in every environment, so it can't
        // keep the argument origins of the first.
        call.env.values.clear();
        if !self
            .seen_calls
            .insert((call.span.clone(), call.type_args.clone(), call.boundary))
        {
            return;
        }
        for value in &self.values {
            queue.extend(call.reaching(output, value));
        }
        self.calls.push(call);
    }
}

/// The resources in the types that the reached bodies handle. A body can
/// release a value whose type isn't known there, and that may close any of
/// them.
#[derive(Default)]
struct HandledResources {
    closes: Vec<Visit>,
    seen: HashSet<(CallableNode, Vec<Ty>, Option<DefId>)>,
    /// The boundaries that release a value of an unknown type.
    released: HashSet<Option<DefId>>,
}

impl HandledResources {
    fn add(&mut self, close: Visit, queue: &mut VecDeque<Visit>) {
        let (body, _, args, _, _, boundary) = &close;
        if !self.seen.insert((body.clone(), args.clone(), *boundary)) {
            return;
        }
        if self.released.contains(boundary) {
            queue.push_back(close);
        } else {
            self.closes.push(close);
        }
    }

    fn release_any(&mut self, boundary: Option<DefId>, queue: &mut VecDeque<Visit>) {
        if self.released.insert(boundary) {
            queue.extend(self.closes.extract_if(.., |close| close.5 == boundary));
        }
    }
}

impl UnknownCall {
    fn reaching(&self, output: &TypeCheckOutput, value: &ResolvedValue) -> Option<Visit> {
        if self.returns_another_type(output, value) {
            return None;
        }
        callback_visit(
            output,
            &self.span,
            value,
            self.site.clone(),
            &self.type_args,
            &self.env,
            &self.path,
            self.boundary,
        )
    }

    /// Whether the function returns a scalar that the call can't produce.
    fn returns_another_type(&self, output: &TypeCheckOutput, value: &ResolvedValue) -> bool {
        #[derive(PartialEq)]
        enum Kind {
            Unit,
            Bool,
            Char,
            String,
        }
        let kind = |ty: &Ty| match ty {
            Ty::Unit => Some(Kind::Unit),
            Ty::Bool => Some(Kind::Bool),
            Ty::Char => Some(Kind::Char),
            Ty::String => Some(Kind::String),
            _ => None,
        };
        let made = match value {
            ResolvedValue::Declaration(id) => output
                .fn_sigs
                .get(id)
                .and_then(|sig| kind(&sig.return_type)),
            ResolvedValue::Closure { span, .. } => {
                output.expr_types.get(span).and_then(|ty| match ty {
                    Ty::Closure { ret, .. } | Ty::Function { ret, .. } => kind(ret),
                    _ => None,
                })
            }
            _ => None,
        };
        let wanted = (!runs_builtin_callback(output, &self.span))
            .then(|| output.expr_types.get(&self.span).and_then(kind))
            .flatten();
        matches!((made, wanted), (Some(made), Some(wanted)) if made != wanted)
    }
}

/// Whether the call at `span` is a builtin that runs its callable argument.
fn runs_builtin_callback(output: &TypeCheckOutput, span: &SpanKey) -> bool {
    matches!(
        output.method_call_rewrites.get(span),
        Some(hew_types::MethodCallRewrite::BuiltinVecHigherOrder { .. })
    )
}

/// The body that the call at `span` runs when it calls `value`.
#[allow(
    clippy::too_many_arguments,
    reason = "a visit joins the call, the callee and the path between them"
)]
fn callback_visit(
    output: &TypeCheckOutput,
    span: &SpanKey,
    value: &ResolvedValue,
    site: Option<(SourceSite, std::sync::Arc<str>, String)>,
    type_args: &[Ty],
    env: &CandidateEnv,
    path: &AdmissionPath,
    boundary: Option<DefId>,
) -> Option<Visit> {
    let (body, args, next_env) = match value {
        ResolvedValue::Declaration(id) => (
            CallableNode::Declaration(*id),
            Vec::new(),
            callee_env(output, span, *id, env),
        ),
        ResolvedValue::Closure {
            span: closure,
            captures,
        } => (
            CallableNode::Closure(closure.clone()),
            type_args.to_vec(),
            closure_env(output, span, closure, captures, env),
        ),
        ResolvedValue::Aggregate { .. }
        | ResolvedValue::Erasure { .. }
        | ResolvedValue::Generator { .. }
        | ResolvedValue::Source { .. }
        | ResolvedValue::Unknown
        | ResolvedValue::EmptyIteration
        | ResolvedValue::Parameter(_) => return None,
    };
    let path = path.entering_callback(&body);
    Some((body, site, args, next_env, path, boundary))
}

/// Check each selected root independently using checker-owned call edges.
#[allow(
    clippy::too_many_lines,
    reason = "one breadth-first traversal keeps dispatch candidates and source-site provenance together"
)]
fn check_profile(
    program: &Program,
    output: &TypeCheckOutput,
    root_source: &str,
    root_label: &str,
    options: &FrontendOptions,
    confined: bool,
) -> Vec<FrontendDiagnostic> {
    if !confined && matches!(options.host_admission, HostAdmission::Off) {
        return Vec::new();
    }
    let generating = !confined && matches!(options.host_admission, HostAdmission::Generate);
    let stdlib = StdlibSources::new(options);
    let graph = call_graph(output, generating, confined, &stdlib);
    let roots = if confined {
        confined_roots(output, &graph, &stdlib)
    } else {
        selected_entries(output, options)
    };
    let requested = match &options.host_admission {
        HostAdmission::Off => 0,
        HostAdmission::ProcessEntry | HostAdmission::Generate => 1,
        HostAdmission::Tests(entries) => entries.len(),
    };
    if !confined && roots.len() != requested {
        return vec![FrontendDiagnostic::coded_message(
            if generating {
                "E_GENERATE_ENTRY"
            } else {
                "E_DETERMINISTIC_ENTRY"
            },
            "a selected host-admission entry has no checked declaration identity",
        )];
    }
    if roots.is_empty() && !confined {
        return Vec::new();
    }
    let mut diagnostics = Vec::new();
    if generating {
        for (site, id) in output.defs.declarations() {
            if site.kind() != DeclarationKind::ExternFunction {
                continue;
            }
            let source_path = output
                .defs
                .module(id)
                .and_then(|module| output.defs.module_source(module));
            if source_path.is_some_and(|path| stdlib.contains(path)) {
                continue;
            }
            let source = source_path
                .and_then(|path| read_source(&options.documents, path).ok())
                .unwrap_or_else(|| root_source.into());
            let filename = source_path
                .map_or_else(|| root_label.to_owned(), |path| path.display().to_string());
            diagnostics.push(FrontendDiagnostic::coded_message_at(
                "E_GENERATE_EXTERN",
                format!("generator declares user extern `{}`; host access must use the admitted standard library", output.defs.name(id)),
                site.span(),
                source.clone(),
                &filename,
            ));
        }
        if !diagnostics.is_empty() {
            return diagnostics;
        }
    }
    let mut reported = HashSet::default();
    let mut reported_confined = HashSet::default();
    let mut reported_indirect = HashSet::default();
    let mut reported_releases = HashSet::default();
    let mut reported_endless = HashSet::default();
    let mut reported_extern = HashSet::default();
    let mut value_facts = hew_types::TypeFactService::new(
        output.type_fact_context.clone(),
        output.type_facts.clone(),
    );
    let mut exprs_by_owner: HashMap<CallableNode, Vec<SpanKey>> = HashMap::default();
    for (span, owner) in &output.suspension_effects.call_owners {
        if output.expr_types.contains_key(span) {
            exprs_by_owner
                .entry(owner.clone())
                .or_default()
                .push(span.clone());
        }
    }
    for spans in exprs_by_owner.values_mut() {
        spans.sort_by_key(|span| (span.module_idx, span.start, span.end));
    }
    let mut type_bodies = TypeBodies {
        output,
        erased: confined,
        found: HashMap::default(),
    };
    let mut made = MadeFunctions::default();
    let unowned_functions: Vec<_> = output
        .function_values
        .keys()
        .chain(
            output
                .suspension_effects
                .bodies
                .keys()
                .filter_map(|body| match body {
                    CallableNode::Closure(span) => Some(span),
                    _ => None,
                }),
        )
        .filter(|span| {
            output
                .suspension_effects
                .call_owners
                .get(*span)
                .is_none_or(|owner| confined && in_actor(output, owner))
        })
        .filter_map(|span| MadeFunctions::value_at(output, span, &[]))
        .collect();
    // A generic actor's own types are unknown to a boundary that only holds a
    // reference to it, so nothing bounds what a function it returns can do.
    let untraced_functions = confined
        && unowned_functions.iter().any(|value| {
            let ResolvedValue::Closure { span, .. } = value else {
                return false;
            };
            !source_path(program, output, span.module_idx)
                .is_some_and(|path| stdlib.contains(&path))
                && exprs_by_owner
                    .get(&CallableNode::Closure(span.clone()))
                    .into_iter()
                    .flatten()
                    .any(|expr| output.expr_types[expr].has_type_parameters())
        });
    let mut pending_roots: VecDeque<_> = roots.into_iter().collect();
    let mut covered_boundaries = HashSet::default();
    while let Some(root) = pending_roots.pop_front().or_else(|| {
        confined
            .then(|| {
                output
                    .suspension_effects
                    .confined
                    .iter()
                    .find(|id| !covered_boundaries.contains(*id))
                    .copied()
            })
            .flatten()
    }) {
        // Where nothing outside can hand a function to an entry, every function
        // it can call is one that a reached body makes.
        let closed_program = !confined
            && output
                .fn_sigs
                .get(&root)
                .is_some_and(|sig| sig.params.iter().all(|param| is_plain_data(&param.ty)));
        let mut queue: VecDeque<Visit> = VecDeque::from([(
            CallableNode::Declaration(root),
            None,
            Vec::new(),
            if confined {
                definition_env(output, root)
            } else {
                CandidateEnv::new()
            },
            AdmissionPath::default(),
            None,
        )]);
        // One root's calls don't reach what another makes, except through an
        // actor, which a confined boundary doesn't enter.
        if !confined {
            made = MadeFunctions::default();
        }
        for value in &unowned_functions {
            made.add_value(output, value.clone(), &mut queue);
        }
        let mut visited = HashSet::default();
        let mut entered = HashSet::default();
        let mut context_cost = 0;
        let mut grown = GrownInstances::default();
        let mut resources = HandledResources::default();
        let mut handled_resources = HashSet::default();
        let mut handled_types: HashMap<Option<DefId>, HashSet<ResolvedTy>> = HashMap::default();
        while let Some((
            caller,
            user_site,
            type_args,
            mut caller_env,
            mut ancestors,
            mut boundary,
        )) = queue.pop_front()
        {
            if confined {
                if let CallableNode::Declaration(id) | CallableNode::Generator(id) = &caller {
                    if output.suspension_effects.confined.contains(id) {
                        covered_boundaries.insert(*id);
                        if boundary.is_none() {
                            boundary = Some(*id);
                        }
                    }
                }
            }
            if let CallableNode::Declaration(id) | CallableNode::Generator(id) = &caller {
                output.defs.require_checked_body(*id);
            }
            bind_type_context(output, &caller, &type_args, &mut caller_env);
            let substitutions: HashMap<_, _> = caller_env.types.iter().cloned().collect();
            let checking = !confined || boundary.is_some();
            let diagnostic_root = boundary.unwrap_or(root);
            if confined
                && checking
                && !output.suspension_effects.bodies.contains_key(&caller)
                && graph.get(&caller).is_none_or(Vec::is_empty)
            {
                if let Some((site, source, filename)) = user_site.clone().or_else(|| {
                    body_site(
                        program,
                        output,
                        diagnostic_root,
                        root_source,
                        root_label,
                        options,
                    )
                }) {
                    diagnostics.push(confinement_diagnostic(
                        &ancestors,
                        output,
                        diagnostic_root,
                        site,
                        &source,
                        &filename,
                        "a callable without a checked body or authority summary",
                    ));
                }
                continue;
            }

            if confined
                && checking
                && ancestors
                    .bodies
                    .iter()
                    .any(|(ancestor, args)| ancestor == &caller && args != &type_args)
            {
                if let Some((site, source, filename)) = user_site.clone().or_else(|| {
                    body_site(
                        program,
                        output,
                        diagnostic_root,
                        root_source,
                        root_label,
                        options,
                    )
                }) {
                    diagnostics.push(confinement_diagnostic(
                        &ancestors,
                        output,
                        diagnostic_root,
                        site,
                        &source,
                        &filename,
                        "a recursive instance without a finite authority proof",
                    ));
                }
                continue;
            }

            if ancestors.bodies[ancestors.callback_start..]
                .contains(&(caller.clone(), type_args.clone()))
                && !visited.contains(&(
                    caller.clone(),
                    type_args.clone(),
                    env_key(&caller_env),
                    boundary,
                ))
            {
                // Changed origins on a recursive instance have no finite
                // receiver-writeback proof. Keep its formals conservative.
                for values in caller_env.values_mut() {
                    *values = vec![ResolvedValue::Unknown];
                }
            }
            if context_cost > CONTEXT_BUDGET {
                caller_env.values.clear();
            }
            let context = env_key(&caller_env);
            let origins = context.origins();
            if !visited.insert((caller.clone(), type_args.clone(), context, boundary)) {
                continue;
            }
            context_cost += origins;
            if !entered.insert((caller.clone(), type_args.clone(), boundary)) {
                context_cost += REVISIT_COST;
            }
            ancestors.bodies.push((caller.clone(), type_args.clone()));
            for span in exprs_by_owner.get(&caller).into_iter().flatten() {
                if let Some(value) = MadeFunctions::value_at(output, span, &caller_env.types) {
                    made.add_value(output, value, &mut queue);
                }
            }
            let caller_source = match &caller {
                CallableNode::Declaration(id) | CallableNode::Generator(id) => output
                    .defs
                    .module(*id)
                    .and_then(|module| output.defs.module_source(module))
                    .map(std::path::Path::to_path_buf),
                CallableNode::Closure(span) | CallableNode::GeneratorBlock(span) => {
                    source_path(program, output, span.module_idx)
                }
            };
            let caller_is_std = caller_source
                .as_deref()
                .is_some_and(|path| stdlib.contains(path));
            if let CallableNode::Declaration(id) = &caller {
                let deferred = CallableNode::Generator(*id);
                if output.suspension_effects.bodies.contains_key(&deferred) {
                    queue.push_back((
                        deferred,
                        user_site.clone(),
                        type_args.clone(),
                        caller_env.clone(),
                        ancestors.clone(),
                        boundary,
                    ));
                }
            }
            for body in output
                .suspension_effects
                .constructed_bodies
                .get(&caller)
                .into_iter()
                .flatten()
            {
                queue.push_back((
                    body.clone(),
                    user_site.clone(),
                    type_args.clone(),
                    caller_env.clone(),
                    ancestors.clone(),
                    boundary,
                ));
            }

            let mut implicit_releases = Vec::new();
            let mut implicit = Vec::new();
            // A `for` loop's protocol calls and release summaries apply to
            // every checked execution profile.
            if checking {
                for (span, ty) in &output.suspension_effects.iteration_operations {
                    if output.suspension_effects.call_owners.get(span) != Some(&caller) {
                        continue;
                    }
                    let ty = output.instantiate_type(ty, &substitutions);
                    if unbound_parameter(&ty, &substitutions) {
                        continue;
                    }
                    if ty.as_generator().is_some() {
                        let candidates = receiver_actual(output, span)
                            .cloned()
                            .unwrap_or_else(IndirectCallCandidates::unknown);
                        implicit_releases.extend(output.owned_release_targets(
                            &value_facts,
                            &ty,
                            &HashMap::default(),
                            &candidates,
                        ));
                    } else if let Some(calls) =
                        iteration_calls(output, span, &ty, &substitutions, &caller_env)
                    {
                        implicit_releases.extend(output.owned_release_targets(
                            &value_facts,
                            &calls.iterator,
                            &HashMap::default(),
                            &IndirectCallCandidates::unknown(),
                        ));
                        implicit.extend(
                            calls
                                .calls
                                .into_iter()
                                .map(|(method, args)| (span.clone(), method, args)),
                        );
                    } else if confined {
                        if let Some((site, source, filename)) = site_for_call(
                            program,
                            output,
                            root_source,
                            root_label,
                            &options.documents,
                            span,
                        ) {
                            diagnostics.push(confinement_diagnostic(
                                &ancestors,
                                output,
                                diagnostic_root,
                                site,
                                &source,
                                &filename,
                                "an iterator protocol without a checked authority summary",
                            ));
                        }
                    }
                }
                for (span, ty) in &output.suspension_effects.rendering_operations {
                    if output.suspension_effects.call_owners.get(span) != Some(&caller) {
                        continue;
                    }
                    let ty = output.instantiate_type(ty, &substitutions);
                    if unbound_parameter(&ty, &substitutions) {
                        continue;
                    }
                    let calls = ResolvedTy::from_ty(&ty)
                        .ok()
                        .and_then(|ty| value_facts.rendering_calls(&ty).ok());
                    if let Some(calls) = calls {
                        implicit.extend(calls.into_iter().map(|(method, args)| {
                            (
                                span.clone(),
                                method,
                                args.iter().map(ResolvedTy::to_ty).collect::<Vec<_>>(),
                            )
                        }));
                    } else if confined {
                        if let Some((site, source, filename)) = site_for_call(
                            program,
                            output,
                            root_source,
                            root_label,
                            &options.documents,
                            span,
                        ) {
                            diagnostics.push(confinement_diagnostic(
                                &ancestors,
                                output,
                                diagnostic_root,
                                site,
                                &source,
                                &filename,
                                "a Display implementation without a checked authority summary",
                            ));
                        }
                    }
                }
                let mut value_calls = Vec::new();
                for call in graph.get(&caller).into_iter().flatten() {
                    let family = match call.target {
                        CallTarget::Runtime(family)
                        | CallTarget::DeclaredRuntime { family, .. } => Some(family),
                        CallTarget::RuntimeCollection(method) => method.runtime_family(),
                        _ => None,
                    };
                    if let Some(family) = family {
                        value_calls.push((call.span.clone(), family));
                    }
                }
                for (span, storage) in &output.indexed_place_operations {
                    if output.suspension_effects.call_owners.get(span) == Some(&caller) {
                        if let Some((open, refill)) = storage.slot() {
                            value_calls.extend([(span.clone(), open), (span.clone(), refill)]);
                        }
                    }
                }
                let mut value_demands: Vec<_> = output
                    .suspension_effects
                    .value_operations
                    .iter()
                    .filter(|(span, _)| {
                        output.suspension_effects.call_owners.get(*span) == Some(&caller)
                    })
                    .map(|(span, (ty, capability))| (span.clone(), ty.clone(), *capability))
                    .collect();
                for (span, family) in value_calls {
                    let capabilities = family.value_callback_capabilities();
                    if capabilities.is_empty() {
                        continue;
                    }
                    let element = output
                        .suspension_effects
                        .receivers
                        .get(&span)
                        .and_then(|ty| match ty {
                            Ty::Named { args, .. } => args.first().cloned(),
                            _ => None,
                        });
                    for capability in capabilities {
                        value_demands.push((
                            span.clone(),
                            element.clone().unwrap_or(Ty::Error),
                            *capability,
                        ));
                    }
                }
                for (span, ty, capability) in value_demands {
                    let ty = output.instantiate_type(&ty, &substitutions);
                    if unbound_parameter(&ty, &substitutions) {
                        continue;
                    }
                    let selection = ResolvedTy::from_ty(&ty)
                        .ok()
                        .and_then(|ty| value_facts.capability_plan(&ty, capability).ok())
                        .flatten();
                    if let Some(selection) = selection {
                        for (method, args) in selection.calls() {
                            implicit.push((
                                span.clone(),
                                *method,
                                args.iter().map(ResolvedTy::to_ty).collect(),
                            ));
                        }
                    } else if confined {
                        if let Some((site, source, filename)) = site_for_call(
                            program,
                            output,
                            root_source,
                            root_label,
                            &options.documents,
                            &span,
                        ) {
                            diagnostics.push(confinement_diagnostic(
                                &ancestors,
                                output,
                                diagnostic_root,
                                site,
                                &source,
                                &filename,
                                "a value callback without a checked authority summary",
                            ));
                        }
                    }
                }
            }
            implicit.sort_by_key(|(span, ..)| (span.module_idx, span.start, span.end));
            let mut unseen_calls = Vec::new();
            for (span, method, args) in implicit {
                let site = site_for_call(
                    program,
                    output,
                    root_source,
                    root_label,
                    &options.documents,
                    &span,
                )
                .or_else(|| user_site.clone());
                let env = callee_env(output, &span, method, &caller_env);
                let path = ancestors.entering_implicit_call();
                unseen_calls.push((method, site, args, env, path));
            }
            if checking {
                let declared = match &caller {
                    CallableNode::Declaration(id) | CallableNode::Generator(id) => {
                        let signature = output.fn_sigs.get(id).into_iter().flat_map(|sig| {
                            sig.params
                                .iter()
                                .map(|param| &param.ty)
                                .chain([&sig.return_type])
                        });
                        let fields = output
                            .type_defs
                            .get(&NominalId::of_declaration(*id))
                            .into_iter()
                            .flat_map(|def| def.fields.values());
                        signature.chain(fields).collect()
                    }
                    CallableNode::Closure(_) | CallableNode::GeneratorBlock(_) => Vec::new(),
                };
                let handled = exprs_by_owner
                    .get(&caller)
                    .into_iter()
                    .flatten()
                    .filter_map(|span| Some((Some(span), output.expr_types.get(span)?)))
                    .chain(declared.into_iter().map(|ty| (None, ty)));
                for (span, ty) in handled {
                    let ty = output
                        .instantiate_type(ty, &substitutions)
                        .materialize_literal_defaults();
                    if handled_resources.insert((ty.clone(), boundary)) {
                        for release in output.owned_release_targets(
                            &value_facts,
                            &ty,
                            &HashMap::default(),
                            &IndirectCallCandidates::unknown(),
                        ) {
                            let (body, args) = match release {
                                CleanupTarget::Body {
                                    body, type_args, ..
                                } => (body, type_args),
                                CleanupTarget::Unknown(ty) => match declared_close(output, &ty) {
                                    Some(close) => (CallableNode::Declaration(close), Vec::new()),
                                    None => continue,
                                },
                                CleanupTarget::Callable { .. } | CleanupTarget::Suspends => {
                                    continue
                                }
                            };
                            resources.add(
                                (
                                    body,
                                    user_site.clone(),
                                    args,
                                    CandidateEnv::new(),
                                    ancestors.clone(),
                                    boundary,
                                ),
                                &mut queue,
                            );
                        }
                    }
                    let bodies = type_bodies.handle(
                        ResolvedTy::from_ty(&ty).ok(),
                        handled_types.entry(boundary).or_default(),
                    );
                    if bodies.is_empty() {
                        continue;
                    }
                    let site = span
                        .and_then(|span| {
                            site_for_call(
                                program,
                                output,
                                root_source,
                                root_label,
                                &options.documents,
                                span,
                            )
                        })
                        .or_else(|| user_site.clone());
                    unseen_calls.extend(bodies.into_iter().map(|body| {
                        let path = ancestors.entering_type_body(&body);
                        (
                            body.method,
                            site.clone(),
                            body.args,
                            CandidateEnv::new(),
                            path,
                        )
                    }));
                }
            }
            for (method, site, args, env, mut path) in unseen_calls {
                if grown.enter(&mut path, method, &args) {
                    queue.push_back((
                        CallableNode::Declaration(method),
                        site,
                        args,
                        env,
                        path,
                        boundary,
                    ));
                } else if reported_endless.insert((diagnostic_root, method)) {
                    if let Some((site, source, filename)) = site.or_else(|| {
                        body_site(
                            program,
                            output,
                            diagnostic_root,
                            root_source,
                            root_label,
                            options,
                        )
                    }) {
                        diagnostics.push(endless_type_diagnostic(
                            output,
                            diagnostic_root,
                            method,
                            site,
                            &source,
                            &filename,
                            (!confined).then_some(&options.host_admission),
                        ));
                    }
                }
            }
            if checking {
                let mut releases: VecDeque<_> = output
                    .suspension_effects
                    .releases
                    .iter()
                    .filter(|effect| effect.owner == caller)
                    .flat_map(|effect| output.release_targets(&value_facts, effect, &substitutions))
                    .map(|target| (target, caller_env.clone()))
                    .collect();
                releases.extend(
                    implicit_releases
                        .into_iter()
                        .map(|target| (target, caller_env.clone())),
                );
                let mut released_callables = HashSet::default();
                let mut released_erased_targets = HashSet::default();
                while let Some((release, release_env)) = releases.pop_front() {
                    match release {
                        CleanupTarget::Body {
                            body,
                            type_args: cleanup_args,
                            candidates,
                            ..
                        } => {
                            let mut next_env = release_env.clone();
                            if let Some(formal) = output
                                .callable_formals
                                .get(&body)
                                .and_then(|formals| formals.first())
                            {
                                next_env.insert(*formal, actual_values(&candidates, &release_env));
                            }
                            queue.push_back((
                                body,
                                user_site.clone(),
                                cleanup_args,
                                next_env,
                                ancestors.clone(),
                                boundary,
                            ));
                        }
                        CleanupTarget::Callable { ty, candidates } => {
                            for value in resolve_candidates(output, &candidates, &release_env) {
                                match value {
                                    ResolvedValue::Generator { body, captures } => {
                                        queue.push_back((
                                            body,
                                            user_site.clone(),
                                            Vec::new(),
                                            captures.env(),
                                            ancestors.clone(),
                                            boundary,
                                        ));
                                    }
                                    ResolvedValue::Erasure {
                                        site,
                                        value,
                                        captures,
                                    } => {
                                        if let Some(coercion) =
                                            output.dyn_trait_coercions.get(&site)
                                        {
                                            releases.extend(
                                                output
                                                    .owned_release_targets(
                                                        &value_facts,
                                                        &coercion.concrete_type,
                                                        &captures.types.iter().cloned().collect(),
                                                        &value,
                                                    )
                                                    .into_iter()
                                                    .map(|target| (target, captures.env())),
                                            );
                                        } else {
                                            releases.push_back((
                                                CleanupTarget::Unknown(Ty::Error),
                                                captures.env(),
                                            ));
                                        }
                                    }
                                    ResolvedValue::EmptyIteration
                                    | ResolvedValue::Declaration(_)
                                    | ResolvedValue::Parameter(_) => {}
                                    ResolvedValue::Closure { span, captures } => {
                                        if released_callables
                                            .insert((span.clone(), captures.clone()))
                                        {
                                            if output.expr_types.contains_key(&span) {
                                                releases.extend(
                                                    output
                                                        .suspension_effects
                                                        .releases
                                                        .iter()
                                                        .filter(|effect| {
                                                            effect.captured
                                                                && effect.owner
                                                                    == CallableNode::Closure(
                                                                        span.clone(),
                                                                    )
                                                        })
                                                        .flat_map(|effect| {
                                                            output.release_targets(
                                                                &value_facts,
                                                                effect,
                                                                &captures
                                                                    .types
                                                                    .iter()
                                                                    .cloned()
                                                                    .collect(),
                                                            )
                                                        })
                                                        .map(|target| (target, captures.env())),
                                                );
                                            } else if confined {
                                                if let Some((site, source, filename)) =
                                                    user_site.clone().or_else(|| {
                                                        body_site(
                                                            program,
                                                            output,
                                                            diagnostic_root,
                                                            root_source,
                                                            root_label,
                                                            options,
                                                        )
                                                    })
                                                {
                                                    diagnostics.push(confinement_diagnostic( &ancestors,
                                                        output,
                                                        diagnostic_root,
                                                        site,
                                                        &source,
                                                        &filename,
                                                        "cleanup of a callable without checked captures",
                                                    ));
                                                }
                                            }
                                        }
                                    }
                                    _ => {
                                        if confined {
                                            if let Some((site, source, filename)) =
                                                user_site.clone().or_else(|| {
                                                    body_site(
                                                        program,
                                                        output,
                                                        diagnostic_root,
                                                        root_source,
                                                        root_label,
                                                        options,
                                                    )
                                                })
                                            {
                                                let reason = if matches!(ty, Ty::TraitObject { .. })
                                                    || ty.named_builtin()
                                                        == Some(hew_types::BuiltinType::Generator)
                                                {
                                                    format!(
                                                        "cleanup of `{}` without a checked authority summary",
                                                        ty.user_facing()
                                                    )
                                                } else {
                                                    "cleanup of a callable with unknown captured authority".into()
                                                };
                                                diagnostics.push(confinement_diagnostic(
                                                    &ancestors,
                                                    output,
                                                    diagnostic_root,
                                                    site,
                                                    &source,
                                                    &filename,
                                                    &reason,
                                                ));
                                            }
                                        } else if let Ty::TraitObject { .. } = &ty {
                                            // Outside confinement, a dropped trait object
                                            // whose erasure site was lost (e.g. through a
                                            // collection) can release any checked erasure
                                            // into that trait object.
                                            for (coercion_site, coercion) in
                                                &output.dyn_trait_coercions
                                            {
                                                if erases_into(&coercion.target, &ty)
                                                    && released_erased_targets
                                                        .insert(coercion_site.clone())
                                                {
                                                    releases.extend(
                                                        output
                                                            .owned_release_targets(
                                                                &value_facts,
                                                                &coercion.concrete_type,
                                                                &HashMap::default(),
                                                                &IndirectCallCandidates::unknown(),
                                                            )
                                                            .into_iter()
                                                            .map(|target| {
                                                                (target, CandidateEnv::new())
                                                            }),
                                                    );
                                                }
                                            }
                                        } else {
                                            // What an unknown function captured
                                            // is one of the handled resources.
                                            resources.release_any(boundary, &mut queue);
                                        }
                                    }
                                }
                            }
                        }
                        CleanupTarget::Unknown(ty) => {
                            if is_projection(&ty) || (!confined && is_parameter(&ty)) {
                                resources.release_any(boundary, &mut queue);
                                continue;
                            }
                            if confined && unbound_parameter(&ty, &substitutions) {
                                continue;
                            }
                            if !confined {
                                if let Some(close) = declared_close(output, &ty) {
                                    queue.push_back((
                                        CallableNode::Declaration(close),
                                        user_site.clone(),
                                        Vec::new(),
                                        CandidateEnv::new(),
                                        ancestors.clone(),
                                        boundary,
                                    ));
                                    continue;
                                }
                                if !reported_releases
                                    .insert((diagnostic_root, ty.user_facing().to_string()))
                                {
                                    continue;
                                }
                            }
                            if let Some((site, source, filename)) =
                                user_site.clone().or_else(|| {
                                    body_site(
                                        program,
                                        output,
                                        diagnostic_root,
                                        root_source,
                                        root_label,
                                        options,
                                    )
                                })
                            {
                                diagnostics.push(if confined {
                                    confinement_diagnostic(
                                        &ancestors,
                                        output,
                                        diagnostic_root,
                                        site,
                                        &source,
                                        &filename,
                                        &format!(
                                            "cleanup of `{}` without a checked authority summary",
                                            ty.user_facing()
                                        ),
                                    )
                                } else {
                                    unknown_release_diagnostic(
                                        output,
                                        diagnostic_root,
                                        &ty,
                                        site,
                                        &source,
                                        &filename,
                                        generating,
                                    )
                                });
                            }
                        }
                        CleanupTarget::Suspends => {}
                    }
                }
            }
            for call in graph.get(&caller).into_iter().flatten() {
                let current = site_for_call(
                    program,
                    output,
                    root_source,
                    root_label,
                    &options.documents,
                    &call.span,
                );
                let selected_site = if caller_is_std {
                    user_site.clone().or(current)
                } else {
                    current.or_else(|| user_site.clone())
                };
                if confined {
                    if let Some(reason) = confined_primitive_refusal(output, &call.target) {
                        if checking {
                            if let Some((site, source, filename)) = selected_site.clone() {
                                if reported_confined.insert((
                                    diagnostic_root,
                                    filename.clone(),
                                    site.span.start,
                                    reason,
                                )) {
                                    let diagnostic = confinement_diagnostic(
                                        &ancestors,
                                        output,
                                        diagnostic_root,
                                        site,
                                        &source,
                                        &filename,
                                        reason,
                                    );
                                    diagnostics.push(diagnostic);
                                }
                            }
                        }
                        continue;
                    }
                    if matches!(
                        call.target,
                        CallTarget::Runtime(_)
                            | CallTarget::DeclaredRuntime { .. }
                            | CallTarget::Builtin { .. }
                            | CallTarget::RuntimeCollection(_)
                            | CallTarget::RecordConstructor(_)
                            | CallTarget::Extern { .. }
                    ) {
                        // The selected primitive's row owns its effects. Value
                        // callbacks were queued through TypeFactService above.
                        continue;
                    }
                    // A supplied actor reference grants invocation of that service;
                    // its private construction authority is not inherited here.
                    if output.actor_method_dispatch.contains_key(&call.span)
                        || output.actor_delivery_calls.contains_key(&call.span)
                    {
                        continue;
                    }
                }
                if !confined
                    && matches!(
                        call.target,
                        CallTarget::Extern {
                            trusted_compiled_stdlib: false,
                            ..
                        }
                    )
                {
                    if let Some((site, source, filename)) = selected_site {
                        if reported_extern.insert((root, filename.clone(), site.span.start)) {
                            diagnostics.push(opaque_extern_diagnostic(
                                output,
                                root,
                                site,
                                &source,
                                &filename,
                                &options.host_admission,
                            ));
                        }
                    }
                } else if let Some(operation) = (!confined)
                    .then(|| {
                        target_operation(output, &call.target, &stdlib, &options.host_admission)
                    })
                    .flatten()
                {
                    if let Some((site, source, filename)) = selected_site {
                        if !reported.insert((
                            root,
                            filename.clone(),
                            site.span.start,
                            operation.capability,
                        )) {
                            continue;
                        }
                        let name = output.defs.name(root);
                        let message = if generating {
                            format!(
                                "generator `{name}` reaches refused host operation `{}` ({})",
                                site.spelling, operation.capability
                            )
                        } else {
                            format!(
                                "`{}` reaches host operation `{}` ({}), which a deterministic entry cannot schedule",
                                name, site.spelling, operation.capability
                            )
                        };
                        let mut diagnostic = FrontendDiagnostic::coded_message_at(
                            if generating {
                                "E_GENERATE_HOST_OPERATION"
                            } else {
                                "E_DETERMINISTIC_HOST_OPERATION"
                            },
                            message,
                            site.span,
                            source.clone(),
                            &filename,
                        );
                        if let crate::FrontendDiagnosticKind::Message(detail) = &mut diagnostic.kind
                        {
                            let help = match options.host_admission {
                                HostAdmission::ProcessEntry => "run without `--deterministic` or `HEW_DETERMINISTIC`, or remove the host operation from reachable calls".to_string(),
                                HostAdmission::Tests(_) => format!("mark `{name}` `#[real_time]` or remove the host operation from its reachable calls"),
                                HostAdmission::Generate => "remove the host operation from the generator's reachable calls".to_string(),
                                HostAdmission::Off => unreachable!("admission has no selected roots when off"),
                            };
                            detail.help.extend(ancestors.type_body_help(output, root));
                            detail.help.push(help);
                        }
                        diagnostics.push(diagnostic);
                    }
                } else if matches!(call.target, CallTarget::IndirectFunctionValue) {
                    let values = output
                        .indirect_call_candidates
                        .get(&call.span)
                        .map(|candidates| resolve_candidates(output, candidates, &caller_env));
                    let type_args: Vec<_> = output
                        .call_type_args
                        .get(&call.span)
                        .into_iter()
                        .flatten()
                        .map(|ty| output.instantiate_type(ty, &substitutions))
                        .collect();
                    if checking
                        && values.as_ref().is_none_or(|values| {
                            values.iter().any(|value| {
                                matches!(
                                    value,
                                    ResolvedValue::Unknown
                                        | ResolvedValue::Aggregate { .. }
                                        | ResolvedValue::Source { .. }
                                )
                            })
                        })
                    {
                        if (ancestors.implicit
                            || runs_builtin_callback(output, &call.span)
                            || closed_program)
                            && !untraced_functions
                        {
                            made.add_call(
                                output,
                                UnknownCall {
                                    span: call.span.clone(),
                                    site: selected_site.clone(),
                                    type_args: type_args.clone(),
                                    env: caller_env.clone(),
                                    path: ancestors.clone(),
                                    boundary,
                                },
                                &mut queue,
                            );
                        } else if let Some((site, source, filename)) = selected_site.clone() {
                            if reported_indirect.insert((root, filename.clone(), site.span.start)) {
                                let name = output.defs.name(diagnostic_root);
                                let mut diagnostic = FrontendDiagnostic::coded_message_at(
                                    if confined {
                                        "E_CONFINED_INDIRECT_CALL"
                                    } else if generating {
                                        "E_GENERATE_INDIRECT_CALL"
                                    } else {
                                        "E_DETERMINISTIC_INDIRECT_CALL"
                                    },
                                    format!(
                                        "`{name}` reaches indirect call `{}` whose callable target is not fully known",
                                        site.spelling
                                    ),
                                    site.span,
                                    source.clone(),
                                    &filename,
                                );
                                if let crate::FrontendDiagnosticKind::Message(detail) =
                                    &mut diagnostic.kind
                                {
                                    let help = if confined {
                                        "supply a callable whose transitive authority is known at the confined boundary".to_string()
                                    } else {
                                        match options.host_admission {
                                        HostAdmission::ProcessEntry => "run without `--deterministic` or `HEW_DETERMINISTIC`, or call a locally known function".to_string(),
                                        HostAdmission::Tests(_) => format!("mark `{name}` `#[real_time]` or call a locally known function"),
                                        HostAdmission::Generate => "call a function whose target is known during generator admission".to_string(),
                                        HostAdmission::Off => unreachable!("admission has no selected roots when off"),
                                    }
                                    };
                                    detail
                                        .help
                                        .extend(ancestors.type_body_help(output, diagnostic_root));
                                    detail.help.push(help);
                                }
                                diagnostics.push(diagnostic);
                            }
                        }
                    }
                    queue.extend(values.iter().flatten().filter_map(|value| {
                        callback_visit(
                            output,
                            &call.span,
                            value,
                            selected_site.clone(),
                            &type_args,
                            &caller_env,
                            &ancestors,
                            boundary,
                        )
                    }));
                } else if let Some(next) = target_declaration(&call.target) {
                    let substitutions = if confined {
                        substitutions.clone()
                    } else {
                        match &caller {
                            CallableNode::Declaration(id) | CallableNode::Generator(id) => {
                                output.fn_sigs.get(id).map(|sig| {
                                    sig.type_params
                                        .iter()
                                        .copied()
                                        .zip(type_args.iter().cloned())
                                        .collect()
                                })
                            }
                            CallableNode::Closure(_) | CallableNode::GeneratorBlock(_) => None,
                        }
                        .unwrap_or_default()
                    };
                    let next_args: Vec<_> = output
                        .call_type_args
                        .get(&call.span)
                        .into_iter()
                        .flatten()
                        .map(|ty| output.instantiate_type(ty, &substitutions))
                        .collect();
                    let next_args = if output.defs.kind(next) == DeclarationKind::Actor {
                        output
                            .expr_types
                            .get(&call.span)
                            .and_then(Ty::actor_handle_identity)
                            .map_or(next_args, |(_, args)| {
                                args.iter()
                                    .map(|ty| output.instantiate_type(ty, &substitutions))
                                    .collect()
                            })
                    } else if matches!(&caller, CallableNode::Declaration(id) if output.defs.kind(*id) == DeclarationKind::Actor)
                    {
                        type_args.clone()
                    } else {
                        next_args
                    };
                    let mut next_env = actor_callee_env(output, &call.span, next, &caller_env);
                    if !confined
                        && matches!(&caller, CallableNode::Declaration(id) if output.defs.kind(*id) == DeclarationKind::Actor)
                        && matches!(
                            output.defs.kind(next),
                            DeclarationKind::ActorReceive
                                | DeclarationKind::ActorMethod
                                | DeclarationKind::SupervisorMethod
                        )
                    {
                        // A spawned actor's own callback edge has no message
                        // arguments yet; leave its message formals symbolic so
                        // direct host operations and actor-field callables are
                        // checked here while each actual call site supplies its
                        // concrete callable arguments.
                        for formal in output
                            .callable_formals
                            .get(&CallableNode::Declaration(next))
                            .into_iter()
                            .flatten()
                        {
                            next_env
                                .entry(*formal)
                                .or_insert_with(|| vec![ResolvedValue::Parameter(*formal)]);
                        }
                    }
                    queue.push_back((
                        CallableNode::Declaration(next),
                        selected_site,
                        next_args,
                        next_env,
                        ancestors.clone(),
                        boundary,
                    ));
                } else if let CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                } = &call.target
                {
                    let (trait_args, method_args) =
                        trait_method_arguments(output, &call.span, &caller_env);
                    let receiver_param = output.method_call_rewrites.get(&call.span).and_then(
                        |rewrite| match rewrite {
                            hew_types::MethodCallRewrite::StaticTraitDispatch {
                                receiver_type_param,
                                ..
                            } => Some(receiver_type_param),
                            hew_types::MethodCallRewrite::BinderStaticCall(call) => {
                                Some(&call.self_param)
                            }
                            _ => None,
                        },
                    );
                    let concrete = receiver_param
                        .and_then(|parameter| substitutions.get(parameter))
                        .or_else(|| output.suspension_effects.receivers.get(&call.span))
                        .map(|ty| output.instantiate_type(ty, &substitutions))
                        .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
                        .filter(|ty| !ty.to_ty().has_type_parameters());
                    let receivers = concrete.map_or_else(
                        || {
                            if confined {
                                receiver_actual(output, &call.span)
                                    .map(|candidates| {
                                        concrete_receivers(output, candidates, &caller_env)
                                    })
                                    .unwrap_or_default()
                            } else {
                                // An uninstantiated call can reach any checked
                                // concrete receiver in the program.
                                output
                                    .resolved_expr_types
                                    .values()
                                    .filter(|ty| !ty.to_ty().has_type_parameters())
                                    .cloned()
                                    .collect::<BTreeSet<_>>()
                                    .into_iter()
                                    .collect()
                            }
                        },
                        |receiver| vec![receiver],
                    );
                    let mut matched = false;
                    for receiver in receivers {
                        if let Some((candidate, arguments)) = selected_trait_call(
                            output,
                            &receiver,
                            (*declaring_trait, *method),
                            &trait_args,
                            &method_args,
                        ) {
                            matched = true;
                            let next_env = callee_env(output, &call.span, candidate, &caller_env);
                            queue.push_back((
                                CallableNode::Declaration(candidate),
                                selected_site.clone(),
                                arguments,
                                next_env,
                                ancestors.clone(),
                                boundary,
                            ));
                        }
                    }
                    let deferred_receiver = receiver_param
                        .and_then(|parameter| substitutions.get(parameter))
                        .is_some_and(|ty| unbound_parameter(ty, &substitutions));
                    if checking && confined && !matched && !deferred_receiver {
                        if let Some((site, source, filename)) = selected_site.clone() {
                            diagnostics.push(confinement_diagnostic( &ancestors,output, diagnostic_root, site, &source, &filename, "a trait service implementation whose authority is not known in this construction"));
                        }
                    }
                } else if let CallTarget::DynamicVtable { method, .. } = &call.target {
                    if confined {
                        let values = receiver_actual(output, &call.span).map_or_else(
                            || vec![ResolvedValue::Unknown],
                            |candidates| resolve_candidates(output, candidates, &caller_env),
                        );
                        for value in values {
                            if matches!(value, ResolvedValue::Parameter(_)) {
                                continue;
                            }
                            if let Some((candidate, arguments)) =
                                selected_dynamic_call(output, &value, *method)
                            {
                                let mut env =
                                    callee_env(output, &call.span, candidate, &caller_env);
                                if let Some(formal) = output
                                    .callable_formals
                                    .get(&CallableNode::Declaration(candidate))
                                    .and_then(|formals| formals.first())
                                {
                                    env.insert(*formal, vec![value.clone()]);
                                }
                                queue.push_back((
                                    CallableNode::Declaration(candidate),
                                    selected_site.clone(),
                                    arguments,
                                    env,
                                    ancestors.clone(),
                                    boundary,
                                ));
                            } else if checking {
                                if let Some((site, source, filename)) = selected_site.clone() {
                                    diagnostics.push(confinement_diagnostic( &ancestors,output, diagnostic_root, site, &source, &filename, "a dynamic service implementation without a checked authority summary"));
                                }
                            }
                        }
                        continue;
                    }
                    // Outside confinement the call can reach each checked
                    // erasure whose vtable carries this slot.
                    for coercion in output.dyn_trait_coercions.values() {
                        let selected = (|| {
                            let slot = output
                                .trait_object_layouts
                                .get(&coercion.target)?
                                .slots
                                .iter()
                                .find(|slot| slot.method == *method)?;
                            let receiver = ResolvedTy::from_ty(&coercion.concrete_type).ok()?;
                            selected_trait_call(
                                output,
                                &receiver,
                                (slot.declaring_trait, *method),
                                &slot.trait_args,
                                &[],
                            )
                        })();
                        if let Some((candidate, arguments)) = selected {
                            let next_env = callee_env(output, &call.span, candidate, &caller_env);
                            queue.push_back((
                                CallableNode::Declaration(candidate),
                                selected_site.clone(),
                                arguments,
                                next_env,
                                ancestors.clone(),
                                boundary,
                            ));
                        }
                    }
                }
            }
        }
    }
    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{check_file, FrontendDiagnosticKind};
    use hew_parser::ast::Item;
    use hew_types::DeclarationOccurrence;

    #[test]
    fn generator_admits_files_arguments_and_seeded_services() {
        check_source(
            "import std.fs; import std.os; import std.random;\nfn main() { let args = os.args(); println(args.len()); let text = fs.read(\"schema.json\").expect(\"read\"); let _ = fs.write(\"generated/model.hew\", text); println(random.random()); println(instant.now().elapsed().nanos()); }",
            HostAdmission::Generate,
        ).unwrap();
    }

    #[test]
    fn generator_refuses_host_access_through_direct_and_indirect_calls() {
        for source in [
            "import std.os; fn main() { let _ = os.env(\"PATH\"); }",
            "import std.process; fn main() { let _ = process.run(\"true\"); }",
            "import std.stream; fn main() { let _ = stream.open(\"secret\"); }",
            "import std.path; fn main() { let _ = path.glob(\"/*\"); }",
            "import std.os; fn main() { let read = || os.env(\"PATH\"); let _ = read(); }",
            "import std.os; fn invoke(f: fn() -> Option<string>) { let _ = f(); } fn main() { invoke(|| os.env(\"PATH\")); }",
            "import std.os; fn empty() -> Option<string> { .None } fn read() -> Option<string> { os.env(\"PATH\") } type Holder { action: fn[clone]() -> Option<string>; } impl Holder { fn replace(var self) { self.action = read; } fn through_helper(var self, n: i64) { self.replace(); if n > 0 { self.through_helper(n - 1); } } } fn main() { var holder = Holder { action: empty }; for _index in 0..2 { let _ = holder.action(); holder.through_helper(1); } }",
            "import std.os; actor Worker { receive fn inspect() { let _ = os.env(\"PATH\"); } } fn main() { let worker = spawn Worker; let _ = worker.inspect(); stop(worker); }",
            "import std.os; actor Worker { #[on(start)] fn boot() { let _ = os.env(\"PATH\"); } } fn main() { let worker = spawn Worker; stop(worker); }",
            "import std.os; #[resource] type Token { value: i64; } impl Token { fn close(consume self) { let _ = os.env(\"PATH\"); } } fn main() { let token = Token { value: 1 }; }",
            "import std.os; trait Reader { fn read(self) -> i64 { let _ = os.env(\"PATH\"); 1 } } type Token {} impl Reader for Token {} fn main() { let token = Token {}; println(token.read()); }",
            "import std.os; type Token {} impl Display for Token { fn fmt(self) -> string { let _ = os.env(\"PATH\"); \"token\" } } fn main() { let token = Token {}; println(f\"{token}\"); }",
        ] {
            let failure = check_source(source, HostAdmission::Generate).expect_err(source);
            assert!(
                failure.contains("E_GENERATE_HOST_OPERATION"),
                "{source}: {failure}"
            );
        }
    }

    #[test]
    fn generator_refuses_unreachable_user_extern_declarations() {
        let failure = check_source(
            "extern \"C\" { fn getpid() -> i64; } fn main() { println(\"safe\"); }",
            HostAdmission::Generate,
        )
        .unwrap_err();
        assert!(failure.contains("E_GENERATE_EXTERN"), "{failure}");
    }

    #[test]
    fn generator_requires_typecheck() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("generate.hew");
        std::fs::write(&path, "fn main() {}").unwrap();
        let options = FrontendOptions {
            no_typecheck: true,
            host_admission: HostAdmission::Generate,
            ..FrontendOptions::default()
        };
        let failure = check_file(path.to_str().unwrap(), &options).unwrap_err();
        assert!(failure.diagnostics.iter().any(|diagnostic| matches!(&diagnostic.kind, FrontendDiagnosticKind::Message(message) if message.code == "E_GENERATE_TYPECHECK_REQUIRED")));
    }

    #[test]
    fn confined_refusals_follow_declaration_order() {
        // Every confined root reaches the same acquisition; each refusal is
        // charged to its own root, in the order the roots are declared.
        let names: Vec<String> = (0..12).map(|index| format!("boundary_{index}")).collect();
        let roots: Vec<String> = names
            .iter()
            .map(|name| format!("#[confined]\nfn {name}() {{ acquire(); }}"))
            .collect();
        let roots = roots.join("\n");
        let source = format!(
            "import std.fs;\nfn acquire() {{ let _ = fs.open_read(\"ungranted.txt\"); }}\n{roots}\nfn main() {{}}\n"
        );
        let directory = tempfile::tempdir().expect("temporary source directory");
        let path = directory.path().join("confined.hew");
        std::fs::write(&path, source).expect("write source");
        let failure = check_file(
            path.to_str().expect("UTF-8 path"),
            &FrontendOptions::default(),
        )
        .expect_err("confined roots reach ambient authority");
        let reported: Vec<&str> = failure
            .diagnostics
            .iter()
            .filter_map(|diagnostic| match &diagnostic.kind {
                FrontendDiagnosticKind::Message(message)
                    if message.code == "E_CONFINED_AUTHORITY" =>
                {
                    names
                        .iter()
                        .find(|name| message.message.contains(&format!("`{name}`")))
                        .map(String::as_str)
                }
                _ => None,
            })
            .collect();
        assert_eq!(reported, names);
    }

    fn check_source(source: &str, admission: HostAdmission) -> Result<(), String> {
        let directory = tempfile::tempdir().expect("temporary source directory");
        let path = directory.path().join("admission.hew");
        std::fs::write(&path, source).expect("write source");
        let options = FrontendOptions {
            host_admission: admission,
            ..FrontendOptions::default()
        };
        match check_file(path.to_str().expect("UTF-8 path"), &options) {
            Ok(_) => Ok(()),
            Err(failure) => {
                let messages = failure
                    .diagnostics
                    .iter()
                    .filter_map(|diagnostic| match &diagnostic.kind {
                        FrontendDiagnosticKind::Message(message) => {
                            Some(format!("{}: {}", message.code, message.message))
                        }
                        FrontendDiagnosticKind::Type(error) => Some(format!("{error:?}")),
                        _ => None,
                    })
                    .collect::<Vec<_>>();
                Err(format!("{}: {messages:?}", failure.message))
            }
        }
    }

    fn selected_test(source: &str, name: &str) -> DeclarationOccurrence {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
        let (_, span) = parsed
            .program
            .items
            .iter()
            .find(|(item, _)| matches!(item, Item::Function(function) if function.name.name.as_str() == name))
            .expect("selected test declaration");
        DeclarationOccurrence::new(None, span, DeclarationKind::Function, 0)
    }

    #[test]
    fn process_options_require_host_admission() {
        let source = r#"
import std.process as child;

#[test]
fn launch() {
    let _ = child.start(
        child.command("unused", []),
        child.inherited_options(),
    );
}

fn main() { launch(); }
"#;
        // Check the source is valid for native execution before testing the
        // three restricted entry points. The test never executes a child.
        check_source(source, HostAdmission::Off).unwrap();
        let selection = selected_test(source, "launch");
        for (admission, code) in [
            (HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
            (
                HostAdmission::ProcessEntry,
                "E_DETERMINISTIC_HOST_OPERATION",
            ),
            (
                HostAdmission::Tests(vec![selection]),
                "E_DETERMINISTIC_HOST_OPERATION",
            ),
        ] {
            let failure = check_source(source, admission).unwrap_err();
            assert!(failure.contains(code), "{failure}");
            assert!(failure.contains("process-execution"), "{failure}");
        }
    }

    #[test]
    fn process_entry_refuses_reachable_tcp_listen() {
        let source = "import std.net;\n\nfn helper() {\n    match net.listen(\":0\") {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n\nfn main() {\n    helper();\n}\n";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(failure.contains("net.listen"), "{failure}");
    }

    #[test]
    fn unreachable_host_helper_does_not_block_process_entry() {
        let source = "import std.net;\n\nfn unused() {\n    match net.listen(\":0\") {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n\nfn main() {\n    println(\"safe\");\n}\n";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn aliased_std_module_keeps_its_host_identity() {
        let source = "import std.net as wire;\n\nfn main() {\n    match wire.listen(\":0\") {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(failure.contains("wire.listen"), "{failure}");
    }

    #[test]
    fn a_user_function_with_a_host_like_name_is_admitted() {
        let source = "fn listen() -> i64 { 7 }\nfn main() { println(listen()); }";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn selected_test_does_not_inherit_real_time_siblings_operation() {
        let source = "import std.net;\n\n#[test]\nfn safe() {\n    println(\"safe\");\n}\n\n#[test]\n#[real_time]\nfn socket() {\n    match net.listen(\":0\") {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n";
        let selection = selected_test(source, "safe");
        check_source(source, HostAdmission::Tests(vec![selection])).unwrap();
    }

    #[test]
    fn selected_test_refuses_stdin_read() {
        let source = "import std.io;\n#[test] fn input() { let line = io.read_line().expect(\"standard I/O\") ?? \"\"; println(line); }";
        let selection = selected_test(source, "input");
        let failure = check_source(source, HostAdmission::Tests(vec![selection])).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(failure.contains("io.read_line"), "{failure}");
    }

    #[test]
    fn dynamic_trait_call_includes_checked_implementer() {
        let source = "import std.io;\n\ntrait Reader {\n    fn[suspends] read(self) -> string;\n}\n\ntype Host {\n    n: i64;\n}\n\nimpl Reader for Host {}\n\nimpl Host {\n    fn read(self) -> string {\n        io.read_line().expect(\"standard I/O\") ?? \"\"\n    }\n}\n\nfn inspect(value: dyn Reader) -> string {\n    value.read()\n}\n\nfn main() {\n    let erased: dyn Reader = Host { n: 1 };\n    println(inspect(erased));\n}\n";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn static_trait_dispatch_includes_checked_implementer() {
        let source = "import std.io;\n\ntrait Reader {\n    fn read(self) -> string;\n}\n\ntype Host {\n    n: i64;\n}\n\nimpl Reader for Host {}\n\nimpl Host {\n    fn read(self) -> string {\n        io.read_line().expect(\"standard I/O\") ?? \"\"\n    }\n}\n\nfn inspect<T: Reader>(value: T) -> string {\n    value.read()\n}\n\nfn main() {\n    println(inspect(Host { n: 1 }));\n}\n";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn static_trait_dispatch_excludes_unused_implementer() {
        let source = "import std.io;\n\ntrait Reader {\n    fn read(self) -> string;\n}\n\ntype Safe {\n    n: i64;\n}\n\nimpl Reader for Safe {}\n\nimpl Safe {\n    fn read(self) -> string {\n        \"safe\"\n    }\n}\n\ntype Host {\n    n: i64;\n}\n\nimpl Reader for Host {}\n\nimpl Host {\n    fn read(self) -> string {\n        io.read_line().expect(\"standard I/O\") ?? \"\"\n    }\n}\n\nfn inspect<T: Reader>(value: T) -> string {\n    value.read()\n}\n\nfn main() {\n    println(inspect(Safe { n: 1 }));\n}\n";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn authenticated_actor_acquisition_requires_real_time() {
        let declaration =
            "import std.net;\nactor Worker { #[wire] receive fn ping() -> i64 { 21 } }\n";
        for (setup, call, operation) in [
            (
                "let worker = spawn Worker;",
                r#"Node.publish("worker", worker, visibility: .Local)"#,
                "Node.publish",
            ),
            ("", r#"Node.lookup<Worker>("worker")"#, "Node.lookup"),
            ("", "Node.peer(Node.id().expect(\"node\"))", "Node.peer"),
            (
                "let peer = Node.peer(Node.id().expect(\"node\")).expect(\"peer\");",
                "peer.receive_service<Worker>()",
                "receive_service",
            ),
        ] {
            let source = format!("{declaration}fn main() {{ {setup} let _ = {call}; }}");
            let failure = check_source(&source, HostAdmission::ProcessEntry).unwrap_err();
            assert!(
                failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
                "{failure}"
            );
            assert!(
                failure.contains(operation),
                "the acquisition itself must be refused: {failure}"
            );
        }
    }

    #[test]
    fn one_source_call_reports_one_host_operation() {
        let source = "import std.net;\n\nfn main() {\n    match net.listen(\":0\") {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert_eq!(
            failure.matches("E_DETERMINISTIC_HOST_OPERATION").count(),
            1,
            "{failure}"
        );
    }

    #[test]
    fn process_entry_suggests_run_mode_instead_of_test_attribute() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("run.hew");
        std::fs::write(
            &path,
            "import std.io;\nfn main() { let line = io.read_line().expect(\"standard I/O\") ?? \"\"; println(line); }",
        )
        .unwrap();
        let options = FrontendOptions {
            host_admission: HostAdmission::ProcessEntry,
            ..FrontendOptions::default()
        };
        let failure = check_file(path.to_str().unwrap(), &options).unwrap_err();
        let help = failure
            .diagnostics
            .iter()
            .find_map(|diagnostic| match &diagnostic.kind {
                FrontendDiagnosticKind::Message(message)
                    if message.code == "E_DETERMINISTIC_HOST_OPERATION" =>
                {
                    Some(&message.help)
                }
                _ => None,
            })
            .expect("deterministic host diagnostic");
        assert!(help.iter().any(|line| line.contains("--deterministic")));
        assert!(!help.iter().any(|line| line.contains("#[real_time]")));
    }

    #[test]
    fn known_lambda_actor_and_delivery_view_are_deterministic() {
        for call in [
            "worker(7)",
            "mailbox(worker)(7)",
            "policy(worker, on_full: .Reject)(7)",
        ] {
            let source = format!(
                "fn main() {{ let factor = 3; let worker = actor |n: i64| {{ println(n * factor); }}; let _ = {call}; stop(worker); stopped(worker); }}"
            );
            check_source(&source, HostAdmission::ProcessEntry).unwrap();
        }
    }

    #[test]
    fn lambda_actor_delivery_cannot_hide_a_host_operation() {
        for call in ["worker(7)", "mailbox(worker)(7)"] {
            let source = format!(
                "import std.io; fn main() {{ let worker = actor |n: i64| {{ let line = io.read_line().expect(\"standard I/O\") ?? \"\"; println(line); }}; let _ = {call}; stop(worker); stopped(worker); }}"
            );
            let failure = check_source(&source, HostAdmission::ProcessEntry).unwrap_err();
            assert!(
                failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
                "{failure}"
            );
            assert!(
                !failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
                "{failure}"
            );
        }
    }

    #[test]
    fn invoked_closure_cannot_hide_stdin_read() {
        for source in [
            "import std.io;\nfn main() { let reader = || io.read_line().expect(\"standard I/O\") ?? \"\"; println(reader()); }",
            "import std.io;\nactor Worker { receive fn read(reader: fn[send, suspends]() -> string) -> string { reader() } } fn main() { let worker = spawn Worker; let _ = worker.read(|| io.read_line().expect(\"standard I/O\") ?? \"\"); stop(worker); }",
        ] {
            let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
            assert!(
                failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
                "{failure}"
            );
            assert!(
                !failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
                "{failure}"
            );
        }
    }

    #[test]
    fn unused_closure_does_not_admit_its_host_operation() {
        let source = "import std.io;\nfn main() { let unused = || io.read_line().expect(\"standard I/O\") ?? \"\"; println(\"safe\"); }";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn implicit_default_call_belongs_to_the_inner_closure() {
        let source = r#"
import std.io;

fn read_status() -> i64 {
    let _ = io.read_line().expect("standard I/O");
    1
}

fn status(value: i64 = read_status()) -> i64 { value }

fn main() {
    let outer = || {
        let inner = || status();
        0
    };
    println(outer());
}
"#;
        // The omitted argument adds a call site with a synthetic span. Its
        // default provider is reached only when the inner closure is called.
        let invoked = source.replace("        0\n", "        inner()\n");
        for (admission, code) in [
            (HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
            (
                HostAdmission::ProcessEntry,
                "E_DETERMINISTIC_HOST_OPERATION",
            ),
        ] {
            check_source(source, admission.clone()).expect("inner closure is never invoked");
            let failure = check_source(&invoked, admission).expect_err("inner closure reads stdin");
            assert_eq!(failure.matches(code).count(), 1, "{failure}");
        }
    }

    #[test]
    fn selected_branch_closure_reaches_host_operation() {
        let source = "import std.io;\nfn main() { let reader: fn[suspends]() -> string = if true { || \"safe\" } else { || io.read_line().expect(\"standard I/O\") ?? \"\" }; println(reader()); }";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn vector_iteration_resolves_every_callable_at_the_call_site() {
        let source = r#"import std.io;
fn apply(calls: Vec<fn[suspends]() -> string>) {
    for call in calls.iter() { println(call()); }
}
fn local() -> string { "local" }
fn main() {
    let calls: Vec<fn[suspends]() -> string> = [local, || "safe"];
    apply(calls);
}"#;
        check_source(source, HostAdmission::ProcessEntry).expect("both elements are known");
        let host = source.replace(r#"|| "safe""#, r#"|| io.read_line().expect("input") ?? """#);
        let failure = check_source(&host, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(
            !failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
            "{failure}"
        );

        let selection = selected_test(source, "apply");
        let failure = check_source(source, HostAdmission::Tests(vec![selection])).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
            "{failure}"
        );
    }

    #[test]
    fn first_ok_preserves_producer_effects_through_loop_writes() {
        let source = r#"import std.io;
import std.concurrency;
fn main() {
    var calls: Vec<fn[send, suspends]() -> Result<string, string>> = Vec.new();
    var i = 0;
    while i < 2 {
        calls.push(|| Result.Ok("safe"));
        i = i + 1;
    }
    let _ = concurrency.first_ok(calls);
}"#;
        check_source(source, HostAdmission::ProcessEntry).expect("known producers");
        let host = source.replace(r#""safe""#, r#"io.read_line().expect("input") ?? """#);
        let failure = check_source(&host, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn opaque_function_parameter_is_refused() {
        let source = "fn call_reader(reader: fn() -> string) { println(reader()); }";
        let selection = selected_test(source, "call_reader");
        let failure = check_source(source, HostAdmission::Tests(vec![selection])).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
            "{failure}"
        );
    }

    #[test]
    fn known_function_parameter_is_admitted_from_its_call_site() {
        for source in [
            "fn call_reader(reader: fn() -> string) { println(reader()); }\nfn main() { call_reader(|| \"safe\"); }",
            "fn repeat(reader: fn[clone]() -> string, n: i64) -> string { if n == 0 { return reader(); } repeat(reader, n - 1) } fn main() { println(repeat(|| \"safe\", 3)); }",
        ] {
            check_source(source, HostAdmission::ProcessEntry).unwrap();
        }
    }

    #[test]
    fn known_function_value_is_admitted() {
        for source in [
            "fn answer() -> i64 { 7 }\nfn main() { let selected: fn() -> i64 = answer; println(selected()); }",
            "fn answer() -> i64 { 1 } type Holder { action: fn[clone]() -> i64; } fn main() { let holder = Holder { action: answer }; let value: i64 = holder.action(); println(value); }",
        ] {
            check_source(source, HostAdmission::ProcessEntry).unwrap();
        }
    }

    #[test]
    fn user_extern_without_a_manifest_capability_is_refused() {
        let source = "extern \"C\" { fn getpid() -> i64; }\nfn main() { let pid = unsafe { getpid() }; println(pid); }";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(failure.contains("getpid"), "{failure}");
    }

    #[test]
    fn imported_methods_use_their_checked_rewrite() {
        let source = "import std.text.semver;\nfn main() fails semver.VersionError { let version = semver.parse(\"1.2.3-beta\")?; assert(version.pre() == .Some(\"beta\")); }";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn imported_iterator_combinators_preserve_callback_origin() {
        let source = "fn main() { var v: Vec<string> = Vec.new(); v.push(\"a\"); let result = v.into_iter().map(|s: string| s + \"!\").collect(); assert(result.len() == 1); }";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn imported_numeric_folds_preserve_concrete_iterator_arguments() {
        check_source(
            "fn main() { let values = [1.0, 2.0].into_iter(); \
             println(values.sum()); }",
            HostAdmission::ProcessEntry,
        )
        .expect("a numeric fold must select the concrete iterator implementation");
    }

    #[test]
    fn collected_iterator_reaches_its_callback_host_operation() {
        let source = "import std.process;\nfn main() { var v: Vec<i64> = Vec.new(); v.push(1); let result = v.into_iter().map(|n: i64| { let _ = process.start(process.command(\"true\", Vec.new())); n }).collect(); assert(result.len() == 1); }";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
        assert!(
            !failure.contains("E_DETERMINISTIC_INDIRECT_CALL"),
            "{failure}"
        );
    }

    #[test]
    fn adapter_chain_keeps_every_callback_known() {
        // Each adapter names the one before it as its item source, so only
        // the whole instance settles the receiver of an inner `next`.
        let chain = |callback: &str| {
            format!(
                "import std.process;\n\
                 fn main() {{ let found = [1, 2].iter().map(|n: i64| {{ {callback} n }})\
                 .filter(|n: i64| n > 1).take(1).any(|n: i64| n == 2); assert(found); }}"
            )
        };
        check_source(&chain(""), HostAdmission::ProcessEntry).unwrap();
        let failure = check_source(
            &chain("let _ = process.start(process.command(\"true\", Vec.new()));"),
            HostAdmission::ProcessEntry,
        )
        .unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn for_loop_over_an_adapter_reaches_its_callback_host_operation() {
        let source = "import std.process;\nfn main() { var v: Vec<i64> = Vec.new(); v.push(1); for n in v.into_iter().map(|n: i64| { let _ = process.start(process.command(\"true\", Vec.new())); n }) { println(n); } }";
        let failure = check_source(source, HostAdmission::ProcessEntry).unwrap_err();
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn uncollected_iterator_does_not_invoke_its_callback() {
        let source = "import std.process;\nfn main() { var v: Vec<i64> = Vec.new(); v.push(1); let unused = v.into_iter().map(|n: i64| { let _ = process.start(process.command(\"true\", Vec.new())); n }); println(\"safe\"); }";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn imported_function_value_uses_checked_declaration() {
        let directory = tempfile::tempdir().expect("temporary source directory");
        let path = directory.path().join("admission.hew");
        std::fs::write(
            directory.path().join("host.hew"),
            "import std.io;\npub fn read() -> string { io.read_line().expect(\"standard I/O\") ?? \"\" }",
        )
        .expect("write imported source");
        std::fs::write(
            &path,
            "import host;\nfn main() { let f: fn[suspends]() -> string = host.read; println(f()); }",
        )
        .expect("write entry source");
        let options = FrontendOptions {
            host_admission: HostAdmission::ProcessEntry,
            ..FrontendOptions::default()
        };
        let failure = check_file(path.to_str().unwrap(), &options).unwrap_err();
        assert!(
            failure.diagnostics.iter().any(|diagnostic| matches!(
                &diagnostic.kind,
                FrontendDiagnosticKind::Message(message)
                    if message.code == "E_DETERMINISTIC_HOST_OPERATION"
            )),
            "{failure:?}"
        );
        assert!(
            !failure.diagnostics.iter().any(|diagnostic| matches!(
                &diagnostic.kind,
                FrontendDiagnosticKind::Message(message)
                    if message.code == "E_DETERMINISTIC_INDIRECT_CALL"
            )),
            "{failure:?}"
        );
    }

    #[test]
    fn deterministic_entry_requires_checked_identity() {
        let failure = check_source("fn helper() {}", HostAdmission::ProcessEntry).unwrap_err();
        assert!(failure.contains("E_DETERMINISTIC_ENTRY"), "{failure}");
    }

    #[test]
    fn host_admission_cannot_be_bypassed_with_no_typecheck() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("unchecked.hew");
        std::fs::write(&path, "fn main() {}").unwrap();
        let options = FrontendOptions {
            no_typecheck: true,
            host_admission: HostAdmission::ProcessEntry,
            ..FrontendOptions::default()
        };
        let failure = check_file(path.to_str().unwrap(), &options).unwrap_err();
        assert!(failure.diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            FrontendDiagnosticKind::Message(message)
                if message.code == "E_DETERMINISTIC_TYPECHECK_REQUIRED"
        )));
    }

    #[test]
    fn generator_refuses_linear_abandon_hooks() {
        for source in [
            "import std.os;\n#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { let _ = os.env(\"PATH\"); } }\nfn main() { let t = Ticket { value: 1 }; abandon(t); }",
            "import std.os;\n#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { let _ = os.env(\"PATH\"); } fn redeem(consume self) {} }\nfn main() { let t = Ticket { value: 1 }; t.redeem(); }",
            "import std.os;\n#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { let _ = os.env(\"PATH\"); } }\ntype Wrap { inner: Ticket; }\nfn main() { let w = Wrap { inner: Ticket { value: 1 } }; abandon(w); }",
            "import std.os;\n#[linear] type Ticket<T> { value: T; }\nimpl<T> Ticket<T> { #[on(abandon)] fn drop_ticket(consume self) { let _ = os.env(\"PATH\"); } }\nfn drop_any<T>(consume x: T) { abandon(x); }\nfn main() { drop_any(Ticket { value: 1 }); }",
        ] {
            let failure = check_source(source, HostAdmission::Generate).expect_err(source);
            assert!(
                failure.contains("E_GENERATE_HOST_OPERATION"),
                "{source}: {failure}"
            );
        }
    }

    #[test]
    fn safe_linear_abandon_is_admitted_in_generate_and_deterministic_modes() {
        let source = "#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { println(self.value); } }\nfn main() { let t = Ticket { value: 7 }; abandon(t); }";
        check_source(source, HostAdmission::Generate).unwrap();
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }

    #[test]
    fn deterministic_entry_and_tests_refuse_actor_message_and_lifecycle_callbacks() {
        for source in [
            "import std.net;\nactor Worker { receive fn inspect() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; let _ = w.inspect(); stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { receive fn inspect() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; let _ = mailbox(w).inspect(); stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { receive fn inspect() { let _ = net.listen(\":0\"); } }\nfn poke(w: Worker) { let _ = mailbox(w).inspect(); }\n#[test] fn probe() { let w = spawn Worker; poke(w); stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { receive fn inspect() { let _ = net.listen(\":0\"); } }\nactor Boss { let worker: Worker; receive fn go() { let _ = mailbox(worker).inspect(); } }\n#[test] fn probe() { let w = spawn Worker; let b = spawn Boss { worker: w }; let _ = b.go(); stop(b); stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { #[every(5ms)] receive fn poll() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { #[on(start)] fn boot() { let _ = mailbox(self, after: 5ms).poll(); } receive fn poll() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { #[every(5ms)] receive fn poll() { let _ = net.listen(\":0\"); } }\nsupervisor Pool { child worker: Worker; }\n#[test] fn probe() { let pool = spawn Pool; stop(pool); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { #[on(start)] fn boot() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { #[on(stop)] fn shutdown() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; stop(w); }\nfn main() { probe(); }",
            "import std.net;\nactor Worker { init() { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let w = spawn Worker; stop(w); }\nfn main() { probe(); }",
        ] {
            let selection = selected_test(source, "probe");
            for admission in [
                HostAdmission::ProcessEntry,
                HostAdmission::Tests(vec![selection]),
            ] {
                let failure = check_source(source, admission).expect_err(source);
                assert!(
                    failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
                    "{source}: {failure}"
                );
            }
        }
    }

    #[test]
    fn a_spawned_actor_reaches_only_the_handlers_something_calls() {
        for source in [
            "import std.net;\nactor Client { let calls: i64; receive fn fetch() { let _ = net.listen(\":0\"); } receive fn count() -> i64 { calls } }\n#[test] fn probe() { let c = spawn Client { calls: 0 }; let _ = c.count(); stop(c); }\nfn main() { probe(); }",
            "import std.net;\nactor Client { receive fn fetch() { let _ = net.listen(\":0\"); } }\nsupervisor Pool { child client: Client; }\n#[test] fn probe() { let pool = spawn Pool; stop(pool); }\nfn main() { probe(); }",
        ] {
            let selection = selected_test(source, "probe");
            for admission in [
                HostAdmission::ProcessEntry,
                HostAdmission::Tests(vec![selection]),
            ] {
                check_source(source, admission).unwrap();
            }
        }
        let source = "import std.os;\nactor Client { receive fn fetch() { let _ = os.env(\"PATH\"); } }\nfn main() { let c = spawn Client; stop(c); }";
        let failure = check_source(source, HostAdmission::Generate).expect_err(source);
        assert!(failure.contains("E_GENERATE_HOST_OPERATION"), "{failure}");
    }

    #[test]
    fn vec_pipeline_callbacks_are_followed_in_every_profile() {
        use std::fmt::Write as _;
        let listen = "let _ = net.listen(\":0\");";
        // One body per method, so each refusal has its own source site.
        let methods = [
            ("map", "|n: i64|", "n", "xs.map(F)"),
            ("filter", "|n: i64|", "n > 0", "xs.filter(F)"),
            ("fold", "|a: i64, n: i64|", "a + n", "xs.fold(0, F)"),
            ("reduce", "|a: i64, n: i64|", "a + n", "xs.reduce(F, 0)"),
        ];
        for form in ["inline", "stored", "ask"] {
            let program = |attribute: &str| {
                let mut source = String::from("import std.net;\n");
                for (method, params, result, call) in methods {
                    let effect = if form == "ask" {
                        let _ = writeln!(
                            source,
                            "actor A{method} {{ receive fn hit() {{ {listen} }} }}"
                        );
                        "let _ = w.hit();"
                    } else {
                        listen
                    };
                    let spawn = if form == "ask" {
                        format!("let w = spawn A{method}; ")
                    } else {
                        String::new()
                    };
                    let closure = format!("{params} {{ {effect} {result} }}");
                    let (binding, callback) = if form == "stored" {
                        (format!("let f = {closure}; "), "f")
                    } else {
                        (String::new(), closure.as_str())
                    };
                    let call = call.replace('F', callback);
                    let _ = writeln!(source, "{attribute}fn run_{method}() {{ let xs = [1]; {spawn}{binding}let _ = {call}; }}");
                }
                source + "fn main() { run_map(); run_filter(); run_fold(); run_reduce(); }"
            };
            let plain = program("");
            for (source, admission, code) in [
                (&plain, HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
                (
                    &plain,
                    HostAdmission::ProcessEntry,
                    "E_DETERMINISTIC_HOST_OPERATION",
                ),
                (
                    &program("#[confined] "),
                    HostAdmission::Off,
                    "E_CONFINED_AUTHORITY",
                ),
            ] {
                let failure = check_source(source, admission).expect_err(source);
                assert!(
                    failure.matches(code).count() >= methods.len(),
                    "{form}: {failure}"
                );
            }
        }
    }

    #[test]
    fn a_named_function_is_a_known_callback_in_every_profile() {
        let program = |attribute: &str, host: &str| {
            // A confined function accepts no lazy pipeline over a callback yet.
            let lazy = if attribute.is_empty() {
                "let _ = [1].iter().map(K.f).collect(); "
            } else {
                ""
            };
            format!("import std.net;\ntype K {{ n: i64; }}\nimpl K {{ fn f(n: i64) -> i64 {{ {host} n }} fn keep(n: i64) -> bool {{ n > 0 }} }}\ntype Box2<T> {{ t: T; }}\nimpl<T> Box2<T> {{ fn of(t: T) -> Box2<T> {{ Box2 {{ t: t }} }} }}\nfn twice(f: fn(i64) -> i64) -> Vec<i64> {{ [1].map(f) }}\n{attribute}fn run() {{ let _ = [1].map(to_string); let _ = [1].map(K.f).filter(K.keep); let g = K.f; let _ = [1].map(g); {lazy}let _ = twice(K.f); let _ = [1].map(Box2.of); let _ = g(1); let s = to_string; let _ = s(1); }}\nfn main() {{ run(); }}")
        };
        for (attribute, admission, code) in [
            ("", HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
            (
                "",
                HostAdmission::ProcessEntry,
                "E_DETERMINISTIC_HOST_OPERATION",
            ),
            ("#[confined] ", HostAdmission::Off, "E_CONFINED_AUTHORITY"),
        ] {
            check_source(&program(attribute, ""), admission.clone()).unwrap();
            let failure = check_source(
                &program(attribute, "let _ = net.listen(\":0\");"),
                admission,
            )
            .expect_err("the named function listens");
            assert!(failure.contains(code), "{failure}");
        }
    }

    #[test]
    fn a_framed_sink_reaches_its_encoder() {
        let source = |body: &str| {
            format!("import std.net;\nimport std.stream;\ntype Loud {{}}\nimpl stream.Codec<i64> for Loud {{ fn decode(var self, buf: bytes) -> Result<stream.Decoded<i64>, stream.CodecError> {{ .Ok(stream.Decoded.Incomplete(buf)) }} fn encode(self, item: i64) -> bytes {{ {body} bytes.new() }} }}\nfn main() {{ let (tx, rx): (stream.Sink<bytes>, stream.Stream<bytes>) = stream.pipe(4).expect(\"pipe\"); let sink = tx.framed(Loud {{}}); let _ = sink.send(1); }}")
        };
        for (admission, code) in [
            (HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
            (
                HostAdmission::ProcessEntry,
                "E_DETERMINISTIC_HOST_OPERATION",
            ),
        ] {
            check_source(&source(""), admission.clone()).unwrap();
            let failure = check_source(&source("let _ = net.listen(\":0\");"), admission)
                .expect_err("the encoder listens");
            assert!(failure.contains(code), "{failure}");
        }
    }

    /// Every call the compiler makes without one in the source, each reaching
    /// `HOST` in exactly one body.
    const IMPLICIT_CALLS: &[(&str, &str, &str)] = &[
        ("operator", ADD, "let _ = K { n: 1 } + K { n: 2 };"),
        ("compound assignment", ADD, "var a = K { n: 1 }; a += K { n: 2 };"),
        ("operator in a generic body", "ADD fn sum<T: Add>(a: T, b: T) -> T { a + b }", "let _ = sum(K { n: 1 }, K { n: 2 });"),
        ("subtraction", "impl Sub for K { fn sub(self, other: K) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } - K { n: 2 };"),
        ("negation", "impl Neg for K { fn neg(self) -> K { HOST K { n: 0 } } }", "let _ = -K { n: 1 };"),
        ("multiplication", "impl Mul for K { fn mul(self, other: K) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } * K { n: 2 };"),
        ("division", "impl Div for K { fn div(self, other: K) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } / K { n: 2 };"),
        ("remainder", "impl Rem for K { fn rem(self, other: K) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } % K { n: 2 };"),
        ("scaling", "impl MulBy<i64> for K { fn mul_by(self, n: i64) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } * 2;"),
        ("scaling down", "impl DivBy<i64> for K { fn div_by(self, n: i64) -> K { HOST K { n: 0 } } }", "let _ = K { n: 1 } / 2;"),
        ("explicit clone", CLONE, "let a = K { n: 1 }; let _ = clone a;"),
        ("binding copy", CLONE, "let a = K { n: 1 }; let b = a; let _ = a.n + b.n;"),
        ("element copy", CLONE, "let v = [K { n: 1 }]; let a = v[0]; let _ = a.n + v[0].n;"),
        ("slice", CLONE, "let v = [K { n: 1 }]; let w = v[0..1]; let _ = v.len() + w.len();"),
        ("loop copy", CLONE, "let v = [K { n: 1 }]; for o in v { let _ = o.n; } let _ = v.len();"),
        ("argument copy", "CLONE fn take(k: K) -> i64 { k.n }", "let a = K { n: 1 }; let _ = take(a) + a.n;"),
        ("map read", CLONE, "var m: HashMap<string, K> = HashMap.new(); m.insert(\"a\", K { n: 1 }); let _ = m.get(\"a\");"),
        ("filter", CLONE, "let v = [K { n: 1 }]; let _ = v.filter(|o| o.n > 0);"),
        ("capture", CLONE, "let a = K { n: 1 }; let f = || a.n; let _ = f() + a.n;"),
        ("field copy", "CLONE type Box2 { k: K; }", "let a = Box2 { k: K { n: 1 } }; let _ = clone a;"),
        ("generic clone", "CLONE fn twice<T: Clone>(t: T) -> T { let u = clone t; u }", "let _ = twice(K { n: 1 });"),
        ("variant copy", "CLONE enum E2 { A(K); B; }", "let a = E2.A(K { n: 1 }); let b = a; let _ = (a, b);"),
        ("spawn field and actor argument", "CLONE actor Holder { let k: K; receive fn put(o: K) { let _ = o.n; } }", "let a = K { n: 1 }; let h = spawn Holder { k: a }; let _ = h.put(a); let _ = a.n; stop(h);"),
        ("erased clone", "CLONE trait Named { fn name(self) -> string; } impl Named for K { fn name(self) -> string { \"k\" } }", "let a: dyn (Named + Clone) = K { n: 1 }; let _ = clone a;"),
        ("error conversion", "enum Low { Bad; } impl From<Low> for K { fn from(value: Low) -> K { HOST K { n: 0 } } } fn low() -> Result<i64, Low> { .Err(.Bad) } fn high() -> i64 fails K { low()? }", "let _ = high();"),
        ("conversion in a closure", "enum Low { Bad; } impl From<Low> for K { fn from(value: Low) -> K { HOST K { n: 0 } } } fn low() -> Result<i64, Low> { .Err(.Bad) }", "let f = || -> i64 fails K { low()? }; let _ = f();"),
        ("f-string", DISPLAY, "let _ = f\"{K { n: 1 }}\";"),
        ("println", DISPLAY, "println(K { n: 1 });"),
        ("print", DISPLAY, "print(K { n: 1 });"),
        (
            "named to_string",
            DISPLAY,
            "let _ = [K { n: 1 }].map(to_string);",
        ),
        ("println in a generic body", "DISPLAY fn show<T: Display>(t: T) { println(t); }", "show(K { n: 1 });"),
        ("erased rendering", DISPLAY, "let d: dyn Display = K { n: 1 }; let _ = f\"{d}\";"),
        ("erased to_string", DISPLAY, "let d: dyn Display = K { n: 1 }; let _ = to_string(d);"),
        ("equality", "impl Eq for K { fn eq(self, other: K) -> bool { HOST true } }", "let _ = K { n: 1 } == K { n: 2 };"),
        ("search", "impl Eq for K { fn eq(self, other: K) -> bool { HOST true } }", "let _ = [K { n: 1 }].contains(K { n: 1 });"),
        ("ordering", ORD, "let _ = K { n: 1 } < K { n: 2 };"),
        ("hash", "impl Eq for K { fn eq(self, other: K) -> bool { true } } impl Hash for K { fn hash(self) -> i64 { HOST 1 } }", "var m: HashMap<K, i64> = HashMap.new(); m.insert(K { n: 1 }, 2);"),
        ("index", "impl Index<i64> for K { type Output = i64; fn get(self, index: i64) -> Option<i64> { .Some(1) } fn at(self, index: i64) -> i64 { HOST 1 } }", "let _ = K { n: 1 }[0];"),
        ("iterator", "impl Iterator for K { type Item = i64; fn next(var self) -> Option<i64> { HOST .None } }", "for i in (K { n: 1 }) { let _ = i; }"),
        ("into iterator", "impl IntoIterator for K { type Item = i64; type IntoIter = VecIter<i64>; fn into_iter(consume self) -> VecIter<i64> { HOST [1].into_iter() } }", "for i in (K { n: 1 }) { let _ = i; }"),
        ("trait default", "trait T1 { fn a(self) -> i64 { HOST 1 } } impl T1 for K {}", "let _ = K { n: 1 }.a();"),
        ("default argument", "fn d() -> i64 { HOST 1 } fn e(n: i64 = d()) -> i64 { n }", "let _ = e();"),
        ("close", "#[resource] type R { n: i64; } impl R { fn close(consume self) { HOST } }", "let _r = R { n: 1 };"),
        ("erased close", "#[resource] type R { n: i64; } impl R { fn close(consume self) { HOST } } trait T1 { fn a(self) -> i64; } impl T1 for R { fn a(self) -> i64 { 1 } }", "let _r: dyn T1 = R { n: 1 };"),
        ("abandon", "#[linear] type R { n: i64; } impl R { #[on(abandon)] fn gone(consume self) { HOST } }", "let r = R { n: 1 }; abandon(r);"),
        ("defer", "fn d() { HOST }", "defer d();"),
        ("actor start", "actor A { #[on(start)] fn go() { HOST } }", "let a = spawn A; stop(a);"),
        ("actor stop", "actor A { #[on(stop)] fn go() { HOST } }", "let a = spawn A; stop(a);"),
        ("generator", "gen fn g() -> i64 { HOST yield 1; }", "for i in g() { let _ = i; }"),
    ];
    /// Every way for a function to get into a value whose methods Hew calls.
    const STORED_FUNCTIONS: &[(&str, &str, &str)] = &[
        ("literal", STORED, "let _ = f\"{K { n: 1, show: bad }}\";"),
        ("closure", STORED, "let _ = f\"{K { n: 1, show: |n| { HOST good(n) } }}\";"),
        ("assignment", STORED, "var k = K { n: 1, show: good }; k.show = bad; let _ = f\"{k}\";"),
        ("record update", STORED, "let k = K { n: 1, show: good }; let _ = f\"{K { show: bad, ..k }}\";"),
        ("writeback", "STORED impl K { fn set(var self) { self.show = bad; } }", "var k = K { n: 1, show: good }; k.set(); let _ = f\"{k}\";"),
        ("helper result", "STORED fn make() -> K { K { n: 1, show: bad } }", "let _ = f\"{make()}\";"),
        ("function result", "STORED fn make() -> fn(i64) -> string { bad }", "let _ = f\"{K { n: 1, show: make() }}\";"),
        ("associated function", "STORED type S { n: i64; } impl S { fn b(n: i64) -> string { HOST \"b\" } }", "let _ = f\"{K { n: 1, show: S.b }}\";"),
        ("generic function", "STORED fn pass<T>(t: T) -> string { HOST \"b\" }", "let _ = f\"{K { n: 1, show: pass }}\";"),
        ("generic field", "type K<T> { v: T; f: fn(T) -> string; } impl<T> Display for K<T> { fn fmt(self) -> string { (self.f)(self.v) } } fn bad(n: i64) -> string { HOST \"b\" }", "let _ = f\"{K { v: 1, f: bad }}\";"),
        ("variant", "enum E2 { A(fn(i64) -> string); } impl Display for E2 { fn fmt(self) -> string { match self { .A(f) => f(1) } } } fn bad(n: i64) -> string { HOST \"b\" }", "let _ = f\"{E2.A(bad)}\";"),
        ("helper of the method", "type K { n: i64; show: fn(i64) -> string; } impl Display for K { fn fmt(self) -> string { pass(self) } } fn pass(k: K) -> string { (k.show)(k.n) } fn bad(n: i64) -> string { HOST \"b\" }", "let _ = f\"{K { n: 1, show: bad }}\";"),
        ("comparator", "type K { n: i64; less: fn(i64, i64) -> bool; } impl Eq for K { fn eq(self, other: K) -> bool { self.n == other.n } } impl Ord for K { fn lt(self, other: K) -> bool { (self.less)(self.n, other.n) } fn le(self, other: K) -> bool { true } fn gt(self, other: K) -> bool { true } fn ge(self, other: K) -> bool { true } } fn bad(a: i64, b: i64) -> bool { HOST a < b }", "let _ = K { n: 1, less: bad } < K { n: 2, less: bad };"),
        ("folding", "type K { s: string; fold: fn(string) -> string; } impl Eq for K { fn eq(self, other: K) -> bool { (self.fold)(self.s) == (other.fold)(other.s) } } fn bad(s: string) -> string { HOST s.trim() }", "let _ = K { s: \"a\", fold: bad } == K { s: \"a\", fold: bad };"),
        ("operator returning a stored function", "type K { n: i64; f: fn(i64) -> i64; } impl Add for K { fn add(self, other: K) -> K { K { n: (self.f)(other.n), f: |n| n } } } fn bad(n: i64) -> i64 { HOST n }", "let _ = K { n: 1, f: bad } + K { n: 2, f: bad };"),
        ("unused method", STORED, "let k = K { n: 1, show: bad }; let _ = k.n;"),
    ];
    const STORED: &str = "type K { n: i64; show: fn(i64) -> string; } impl Display for K { fn fmt(self) -> string { (self.show)(self.n) } } fn bad(n: i64) -> string { HOST \"b\" } fn good(n: i64) -> string { \"a\" }";
    const ADD: &str = "impl Add for K { fn add(self, other: K) -> K { HOST K { n: 0 } } }";
    const CLONE: &str = "impl Clone for K { fn clone(self) -> K { HOST K { n: 0 } } }";
    const DISPLAY: &str = "impl Display for K { fn fmt(self) -> string { HOST \"k\" } }";
    const ORD: &str = "impl Eq for K { fn eq(self, other: K) -> bool { true } } impl Ord for K { fn lt(self, other: K) -> bool { HOST true } fn le(self, other: K) -> bool { true } fn gt(self, other: K) -> bool { true } fn ge(self, other: K) -> bool { true } }";

    /// What a confined function may not do at all.
    const NOT_CONFINED: &[&str] = &[
        "println",
        "print",
        "println in a generic body",
        "erased rendering",
        "erased to_string",
        "abandon",
        "operator returning a stored function",
        "close in a close",
        "default method",
        "capture of a stored function",
    ];

    /// The implicit calls `attribute` admits in one program, each kind under
    /// names of its own.
    fn implicit_calls_program(
        cases: &[(&str, &str, &str)],
        attribute: &str,
        host: impl Fn(usize) -> String,
    ) -> String {
        const NAMES: &[&str] = &[
            "K", "E2", "Box2", "Low", "Named", "T1", "R", "A", "Holder", "sum", "take", "twice",
            "low", "high", "show", "d", "e", "g", "make", "pass", "bad", "good", "S", "go", "Make",
        ];
        let mut source = String::from("import std.net;\n");
        let admitted = |kind| attribute.is_empty() || !NOT_CONFINED.contains(kind);
        for (index, (kind, items, body)) in cases.iter().enumerate() {
            if !admitted(kind) {
                continue;
            }
            let items = [
                ("ADD", ADD),
                ("CLONE", CLONE),
                (
                    "RELEASED",
                    "#[resource] type R<T> { v: T; } impl<T> R<T> { fn close(consume self) { HOST } }",
                ),
                (
                    "MADE",
                    "#[resource] type R { v: i64; } impl R { fn close(consume self) { HOST } } trait Make { type Item; fn made(self) -> Self.Item; } type S { n: i64; } impl Make for S { type Item = R; fn made(self) -> R { R { v: self.n } } }",
                ),
                ("DISPLAY", DISPLAY),
                ("ORD", ORD),
                ("STORED", STORED),
            ]
            .iter()
            .find_map(|(name, text)| Some(format!("{text}{}", items.strip_prefix(name)?)))
            .unwrap_or_else(|| (*items).to_owned());
            let declared = if items.contains("type K") {
                ""
            } else {
                "type K { n: i64; } "
            };
            let text = format!("{declared}{items} {attribute}fn run{index}() {{ {body} }}\n");
            for word in text.split_inclusive(|c: char| !c.is_alphanumeric() && c != '_') {
                let name = word.trim_end_matches(|c: char| !c.is_alphanumeric() && c != '_');
                if name == "HOST" {
                    source.push_str(&host(index));
                } else if NAMES.contains(&name) {
                    source += name;
                    source += &index.to_string();
                } else {
                    source.push_str(name);
                }
                source.push_str(&word[name.len()..]);
            }
        }
        source.push_str("fn main() { ");
        for (index, (kind, _, _)) in cases.iter().enumerate() {
            if admitted(kind) {
                source += &["run", &index.to_string(), "(); "].concat();
            }
        }
        source + "}"
    }

    /// Every case is accepted in every profile without its host operation and
    /// refused with it.
    fn check_cases(cases: &[(&str, &str, &str)]) {
        for (attribute, admission, code) in PROFILES {
            check_case_profile(cases, attribute, admission, code);
        }
    }

    const PROFILES: [(&str, HostAdmission, &str); 3] = [
        ("", HostAdmission::Generate, "E_GENERATE_HOST_OPERATION"),
        (
            "",
            HostAdmission::ProcessEntry,
            "E_DETERMINISTIC_HOST_OPERATION",
        ),
        ("#[confined] ", HostAdmission::Off, "E_CONFINED_AUTHORITY"),
    ];

    fn check_case_profile(
        cases: &[(&str, &str, &str)],
        attribute: &str,
        admission: HostAdmission,
        code: &str,
    ) {
        check_source(
            &implicit_calls_program(cases, attribute, |_| String::new()),
            admission.clone(),
        )
        .unwrap();
        let source = implicit_calls_program(cases, attribute, |index| {
            format!("let _ = net.listen(\":{index}\");")
        });
        let directory = tempfile::tempdir().expect("temporary source directory");
        let path = directory.path().join("admission.hew");
        std::fs::write(&path, &source).expect("write source");
        let failure = check_file(
            path.to_str().expect("UTF-8 path"),
            &FrontendOptions {
                host_admission: admission,
                ..FrontendOptions::default()
            },
        )
        .expect_err("every kind listens");
        let refused: HashSet<usize> = failure
            .diagnostics
            .iter()
            .filter_map(|diagnostic| match &diagnostic.kind {
                FrontendDiagnosticKind::Message(message) if message.code == code => {
                    let call = &source[message.span.clone()?];
                    call.split([':', '"']).nth(2)?.parse().ok()
                }
                _ => None,
            })
            .collect();
        let missed: Vec<_> = cases
            .iter()
            .enumerate()
            .filter(|(index, (kind, _, _))| {
                !refused.contains(index) && (attribute.is_empty() || !NOT_CONFINED.contains(kind))
            })
            .map(|(_, (kind, _, _))| *kind)
            .collect();
        assert!(missed.is_empty(), "{code} missed {missed:?}");
    }

    #[test]
    fn every_implicit_call_is_followed_in_every_profile() {
        check_cases(IMPLICIT_CALLS);
    }

    #[test]
    fn a_stored_function_counts_however_it_was_stored() {
        let [generate, process, (attribute, admission, _)] = PROFILES;
        for (attribute, admission, code) in [generate, process] {
            check_case_profile(STORED_FUNCTIONS, attribute, admission, code);
        }
        // A boundary reports one refusal for each host function, so each case
        // needs a program of its own to show that it is refused.
        check_source(
            &implicit_calls_program(STORED_FUNCTIONS, attribute, |_| String::new()),
            admission.clone(),
        )
        .unwrap();
        for case in STORED_FUNCTIONS {
            let source = implicit_calls_program(std::slice::from_ref(case), attribute, |_| {
                "let _ = net.listen(\":0\");".into()
            });
            if source.contains("run0();") {
                check_source(&source, admission.clone()).expect_err(case.0);
            }
        }
    }

    /// One `clone` that copies a value of the next type, `length` types long.
    fn type_chain(length: usize, host: &str) -> String {
        use std::fmt::Write as _;
        let mut source = String::from("import std.net;\n");
        for index in 0..length {
            let body = if index + 1 < length {
                format!(
                    "let k = K{} {{ n: self.n }}; let c = clone k; let _ = c.n;",
                    index + 1
                )
            } else {
                host.to_owned()
            };
            writeln!(source, "type K{index} {{ n: i64; }} impl Clone for K{index} {{ fn clone(self) -> K{index} {{ {body} K{index} {{ n: self.n }} }} }}").expect("write to a string");
        }
        source + "#[confined] fn run() { let k = K0 { n: 1 }; let _ = k.n; } fn main() { run(); }"
    }

    #[test]
    fn a_long_chain_of_types_is_followed_to_its_end() {
        for admission in [HostAdmission::Generate, HostAdmission::Off] {
            check_source(&type_chain(140, ""), admission.clone()).unwrap();
            check_source(&type_chain(140, "let _ = net.listen(\":0\");"), admission)
                .expect_err("the last type listens");
        }
    }

    /// Releases whose type the releasing body doesn't spell.
    const GENERIC_RELEASES: &[(&str, &str, &str)] = &[
        ("integer", "RELEASED", "let _n = R { v: 1 };"),
        ("float", "RELEASED", "let _n = R { v: 1.5 };"),
        ("array", "RELEASED", "let _n = R { v: [1, 2] };"),
        ("option", "RELEASED", "let _n = R { v: Option.Some(1) };"),
        ("tuple", "RELEASED", "let _n = R { v: (1, \"a\", 2.5) };"),
        (
            "close in a close",
            "RELEASED",
            "let _n = R { v: R { v: 1 } };",
        ),
        ("inside a tuple", "RELEASED", "let _n = (R { v: 1 }, 2);"),
        ("inside a vector", "RELEASED", "let _n = [R { v: 1 }];"),
        ("temporary", "RELEASED", "R { v: 1 };"),
        ("discarded", "RELEASED", "let _ = R { v: 1 };"),
        (
            "replaced",
            "RELEASED",
            "var n = R { v: 1 }; n = R { v: 2 }; let _ = n.v;",
        ),
        (
            "captured",
            "RELEASED",
            "let n = R { v: 1 }; let f = move || n.v + 1; let _ = f();",
        ),
        (
            "generic argument",
            "RELEASED fn take<T>(consume _v: T) {}",
            "take(R { v: 1 });",
        ),
        (
            "generic body",
            "RELEASED fn make<T>(v: T) { let _n = R { v: v }; }",
            "make(1);",
        ),
        (
            "associated type",
            "MADE fn go<W: Make>(w: W) { let _a = w.made(); }",
            "go(S { n: 1 });",
        ),
        (
            "associated type in an option",
            "MADE fn go<W: Make>(w: W) { let _a = Option.Some(w.made()); }",
            "go(S { n: 1 });",
        ),
        (
            "associated type replaced",
            "MADE fn go<W: Make>(w: W) { var a = w.made(); a = w.made(); }",
            "go(S { n: 1 });",
        ),
        (
            "associated type passed on",
            "MADE fn take<T>(consume _v: T) {} fn go<W: Make>(w: W) { take(w.made()); }",
            "go(S { n: 1 });",
        ),
        (
            "item of a borrowed iterator",
            "RELEASED type A { n: i64; } impl Iterator for A { type Item = R<i64>; fn next(var self) -> Option<R<i64>> { .None } } fn take<I: Iterator>(var i: I) { let _a = i.next(); }",
            "take(A { n: 1 });",
        ),
        (
            "capture of a stored function",
            "RELEASED",
            "let n = R { v: 1 }; let fs: Vec<fn() -> i64> = [move || n.v]; let _ = fs.len();",
        ),
        (
            "iterator item",
            "RELEASED type A { n: i64; } impl Iterator for A { type Item = R<i64>; fn next(var self) -> Option<R<i64>> { if self.n == 0 { return .None; } self.n -= 1; .Some(R { v: 1 }) } } fn take<I: Iterator>(consume i: I) { for _x in i {} }",
            "take(A { n: 1 });",
        ),
        (
            "default method",
            "RELEASED trait Low { fn low(consume self) -> i64 { 1 } } impl Low for R<i64> {}",
            "let _ = R { v: 1 }.low();",
        ),
    ];

    #[test]
    fn a_release_of_an_inferred_or_generic_type_is_followed() {
        check_cases(GENERIC_RELEASES);
    }

    #[test]
    fn a_type_that_grows_with_each_call_is_refused() {
        let source = "type G<T> { v: T; n: i64; }
impl<T: Clone> Clone for G<T> { fn clone(self) -> G<T> {
    let larger: G<Vec<G<T>>> = G { v: [], n: 1 }; let _ = larger.n;
    G { v: clone self.v, n: self.n }
} }
#[confined] fn run() { let g = G { v: 1, n: 1 }; let _ = g.n; }
fn main() { run(); }";
        for admission in [HostAdmission::Generate, HostAdmission::Off] {
            let error = check_source(source, admission).expect_err("the types have no end");
            assert!(error.contains("have no end"), "{error}");
        }
    }

    #[test]
    fn a_function_a_reached_body_makes_is_known_wherever_it_is_called() {
        for (items, body) in [
            (
                "gen fn make() -> fn(i64) -> i64 { yield held; }",
                "for f in make() { let _ = f(1); }",
            ),
            (
                "actor Holder { let f: fn[send](i64) -> i64; #[on(start)] fn begin() { let _ = f(1); } }",
                "let h = spawn Holder { f: held }; stop(h);",
            ),
            (
                "actor Holder { let f: fn[send](i64) -> i64; #[every(1s)] receive fn tick() { let _ = f(1); } }",
                "let h = spawn Holder { f: held }; stop(h);",
            ),
            (
                "actor Holder { let f: fn[send](i64) -> i64; #[on(link)] fn ended(note: failure.CrashNotification) { let _ = f(1); } }",
                "let h = spawn Holder { f: held }; stop(h);",
            ),
        ] {
            let program = |host: &str| {
                format!("import std.net;\nimport std.failure;\nfn held(n: i64) -> i64 {{ {host} n }}\n{items}\nfn main() {{ {body} }}")
            };
            for admission in [HostAdmission::ProcessEntry, HostAdmission::Generate] {
                check_source(&program(""), admission.clone()).unwrap();
                let error = check_source(&program("let _ = net.listen(\":0\");"), admission)
                    .expect_err("the function listens");
                assert!(error.contains("HOST_OPERATION"), "{error}");
            }
        }
    }

    #[test]
    fn callbacks_wrapped_on_many_paths_stay_within_a_budget() {
        // Two wrappings in each step double the callbacks of the next, and two
        // captures in each closure double the environment it keeps.
        let wrappings = [
            (
                "if n % 2 == 0 { NEXT(|| f() + 1, || g() + 2, n / 2) } else { NEXT(|| g() + 1, || f() + 2, n / 2) }",
                16,
            ),
            ("NEXT(|| f() + g(), || g() - f(), n)", 40),
        ];
        for (wrapping, steps) in wrappings {
            let steps_source = (1..=steps).fold(String::new(), |source, step| {
                let body = wrapping.replace("NEXT", &format!("step{}", step - 1));
                source
                    + &format!("fn step{step}(f: fn[clone]() -> i64, g: fn[clone]() -> i64, n: i64) -> i64 {{ {body} }}\n")
            });
            let program = |last: &str, entry: &str| {
                format!(
                    "import std.net;
fn listens() -> i64 {{ let _ = net.listen(\":0\"); 2 }}
fn step0(f: fn[clone]() -> i64, g: fn[clone]() -> i64, n: i64) -> i64 {{ f() - g() + n }}
{steps_source}{entry} {{ println(step{steps}(|| 1, || 2, 9)); println(step{steps}(|| 1, {last}, 9)); }}"
                )
            };
            check_source(&program("|| 2", "fn main()"), HostAdmission::ProcessEntry).unwrap();
            for admission in [HostAdmission::ProcessEntry, HostAdmission::Generate] {
                let error = check_source(&program("|| listens()", "fn main()"), admission)
                    .expect_err("the last callback listens");
                assert!(error.contains("HOST_OPERATION"), "{error}");
            }
            let check_test = |last: &str| {
                let source = program(last, "#[test] fn property(_values: Vec<i64>)");
                let test = selected_test(&source, "property");
                check_source(&source, HostAdmission::Tests(vec![test]))
            };
            check_test("|| 2").unwrap();
            let error = check_test("|| listens()").expect_err("the last callback listens");
            assert!(error.contains("HOST_OPERATION"), "{error}");
            // A boundary can be handed any function, so an unknown one is
            // refused there.
            let confined = program("|| 2", "fn main() { run(); }\n#[confined] fn run()");
            let error = check_source(&confined, HostAdmission::Off).expect_err("past the budget");
            assert!(error.contains("CONFINED"), "{error}");
        }
    }

    #[test]
    fn recursion_that_reorders_its_arguments_ends() {
        let program = |host: &str| {
            format!(
                "import std.net;
fn drain<A: Clone, B: Clone, C: Clone, D: Clone>(a: A, b: B, c: C, d: D, n: i64) -> i64 {{
    if n > 0 {{
        return drain(b.clone(), c.clone(), d.clone(), a.clone(), n - 1)
            + drain(b.clone(), a.clone(), c.clone(), d.clone(), n - 1);
    }}
    {host} 1
}}
#[test] fn drains() {{ assert(drain(1, \"x\", true, 2.5, 3) == 8); }}"
            )
        };
        let check = |source: &str| {
            let test = selected_test(source, "drains");
            check_source(source, HostAdmission::Tests(vec![test]))
        };
        check(&program("")).unwrap();
        let error = check(&program("let _ = net.listen(\":0\");")).expect_err("the end listens");
        assert!(error.contains("HOST_OPERATION"), "{error}");
    }

    #[test]
    fn a_type_that_names_larger_instances_of_itself_ends() {
        for (ignored, value) in [
            ("type Ignored<T> { stored: i64; }", "Ignored { stored: 2 }"),
            ("type Ignored<T> {}", "Ignored {}"),
        ] {
            let program = |host: &str| {
                format!(
                    "import std.net;
{ignored}
type Node<T> {{ value: T; next: Ignored<Node<Vec<T>>>; }}
impl<T: Display> Display for Node<T> {{ fn fmt(self) -> string {{ {host} f\"{{self.value}}\" }} }}
fn run() {{ let node = Node {{ value: 1, next: {value} }}; let _ = node.value; }}
fn main() {{ run(); }}"
                )
            };
            for admission in [HostAdmission::ProcessEntry, HostAdmission::Generate] {
                check_source(&program(""), admission.clone()).unwrap();
                let error = check_source(&program("let _ = net.listen(\":0\");"), admission)
                    .expect_err("printing a node listens");
                assert!(error.contains("HOST_OPERATION"), "{error}");
            }
            let confined = program("").replace("fn run()", "#[confined] fn run()");
            // A type with no list of what it holds can't be followed to an end,
            // and a boundary refuses what it can't follow.
            let accepted = check_source(&confined, HostAdmission::Off).is_ok();
            assert_eq!(accepted, ignored.contains("stored"), "{ignored}");
        }
    }

    #[test]
    fn a_method_that_needs_two_larger_versions_of_itself_ends() {
        let source = "type W<T> { t: Option<T>; n: i64; }
impl<T> Display for W<T> { fn fmt(self) -> string {
    if self.n == 0 { return \"x\"; }
    let a: W<(T, i64)> = W { t: .None, n: self.n - 1 };
    let b: W<(i64, T)> = W { t: .None, n: self.n - 1 };
    let c = [a]; let d = [b];
    f\"{c:?}{d:?}\"
} }
fn main() { let w: W<i64> = W { t: .None, n: 2 }; let v = [w]; println(f\"{v:?}\"); }";
        let error = check_source(source, HostAdmission::ProcessEntry).expect_err("no end");
        assert!(error.contains("have no end"), "{error}");
    }

    #[test]
    fn a_function_from_an_unfollowed_actor_counts_at_a_confined_boundary() {
        let program = |host: &str| {
            format!(
                "import std.net;
type K {{ n: i64; show: fn[send](i64) -> string; }}
impl Display for K {{ fn fmt(self) -> string {{ (self.show)(self.n) }} }}
actor A {{ receive fn show() -> fn[send](i64) -> string {{ |n| {{ {host} f\"{{n}}\" }} }} }}
#[confined] fn run(a: A) {{ if let .Ok(f) = a.show() {{ let _ = f\"{{K {{ n: 1, show: f }}}}\"; }} }}
fn main() {{ let a = spawn A; run(a); stop(a); }}"
            )
        };
        check_source(&program(""), HostAdmission::Off).unwrap();
        check_source(&program("let _ = net.listen(\":0\");"), HostAdmission::Off)
            .expect_err("the actor's function listens");
    }

    #[test]
    fn pure_vec_pipelines_are_admitted_in_every_profile() {
        let program = |attribute: &str| {
            format!("fn twice(f: fn(i64) -> i64) -> Vec<i64> {{ [1].map(f) }}\nfn over<T: Clone>(v: Vec<T>, f: fn(T) -> T) -> Vec<T> {{ v.map(f) }}\n{attribute}fn run() {{ let keep = |n: i64| n > 0; let _ = [1].map(|n| n + 1).filter(keep).fold(0, |a, n| a + n); let _ = twice(|n| n * 2); let _ = over([\"a\"], |s| s); }}\nfn main() {{ run(); }}")
        };
        check_source(&program(""), HostAdmission::Generate).unwrap();
        check_source(&program(""), HostAdmission::ProcessEntry).unwrap();
        check_source(&program("#[confined] "), HostAdmission::Off).unwrap();
    }

    #[test]
    fn deterministic_entry_and_tests_refuse_implicit_cleanup_and_trait_callbacks() {
        for source in [
            "import std.net;\n#[resource] type Token { value: i64; }\nimpl Token { fn close(consume self) { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let token = Token { value: 1 }; }\nfn main() { probe(); }",
            "import std.net;\n#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { let _ = net.listen(\":0\"); } }\n#[test] fn probe() { let ticket = Ticket { value: 1 }; abandon(ticket); }\nfn main() { probe(); }",
            "import std.net;\ntype Token {}\nimpl Display for Token { fn fmt(self) -> string { let _ = net.listen(\":0\"); \"token\" } }\n#[test] fn probe() { let token = Token {}; println(f\"{token}\"); }\nfn main() { probe(); }",
            "import std.net;\ntype Key { value: i64; }\nimpl Eq for Key { fn eq(self, other: Key) -> bool { let _ = net.listen(\":0\"); self.value == other.value } }\n#[test] fn probe() { let a = Key { value: 1 }; let b = Key { value: 1 }; assert(a == b); }\nfn main() { probe(); }",
            "import std.net;\ntype Key { value: i64; }\nimpl Eq for Key { fn eq(self, other: Key) -> bool { self.value == other.value } }\nimpl Ord for Key { fn lt(self, other: Key) -> bool { let _ = net.listen(\":0\"); self.value < other.value } fn le(self, other: Key) -> bool { self.value <= other.value } fn gt(self, other: Key) -> bool { self.value > other.value } fn ge(self, other: Key) -> bool { self.value >= other.value } }\n#[test] fn probe() { let a = Key { value: 1 }; let b = Key { value: 2 }; assert(a < b); }\nfn main() { probe(); }",
            "import std.net;\ntype Key { value: i64; }\nimpl Eq for Key { fn eq(self, other: Key) -> bool { self.value == other.value } }\nimpl Hash for Key { fn hash(self) -> i64 { let _ = net.listen(\":0\"); self.value } }\n#[test] fn probe() { var m: HashMap<Key, i64> = HashMap.new(); m.insert(Key { value: 1 }, 2); }\nfn main() { probe(); }",
        ] {
            let selection = selected_test(source, "probe");
            for admission in [
                HostAdmission::ProcessEntry,
                HostAdmission::Tests(vec![selection]),
            ] {
                let failure = check_source(source, admission).expect_err(source);
                assert!(
                    failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
                    "{source}: {failure}"
                );
            }
        }
    }

    #[test]
    fn a_dropped_trait_object_reaches_only_erasures_into_its_own_trait() {
        let source = |probe: &str| {
            format!(
                "import std.net;
trait Shape {{ fn area(self) -> i64; }}
trait Conn {{ fn id(self) -> i64; }}
#[resource] type Square {{ side: i64; }}
impl Square {{ fn close(consume self) {{ println(self.side); }} }}
impl Shape for Square {{ fn area(self) -> i64 {{ self.side * self.side }} }}
#[resource] type Socket {{ id: i64; }}
impl Socket {{ fn close(consume self) {{ let _ = net.listen(\":0\"); }} }}
impl Conn for Socket {{ fn id(self) -> i64 {{ self.id }} }}
fn shapes() {{ var all: Vec<dyn Shape> = []; all.push(Square {{ side: 2 }}); }}
fn sockets() {{ var all: Vec<dyn Conn> = []; all.push(Socket {{ id: 1 }}); }}
#[test] fn probe() {{ {probe}(); }}
fn main() {{}}"
            )
        };
        let shapes = source("shapes");
        let selection = selected_test(&shapes, "probe");
        check_source(&shapes, HostAdmission::Tests(vec![selection])).unwrap();

        let sockets = source("sockets");
        let selection = selected_test(&sockets, "probe");
        let failure = check_source(&sockets, HostAdmission::Tests(vec![selection]))
            .expect_err("closing the socket listens");
        assert!(
            failure.contains("E_DETERMINISTIC_HOST_OPERATION"),
            "{failure}"
        );
    }

    #[test]
    fn confined_boundary_refuses_linear_abandon_ambient_authority() {
        let source = "import std.os;\n#[linear] type Ticket { value: i64; }\nimpl Ticket { #[on(abandon)] fn drop_ticket(consume self) { let _ = os.env(\"PATH\"); } }\n#[confined] fn boundary() { let t = Ticket { value: 1 }; abandon(t); }\nfn main() { boundary(); }";
        let failure = check_source(source, HostAdmission::Off).expect_err(source);
        assert!(failure.contains("E_CONFINED_AUTHORITY"), "{failure}");
    }

    #[test]
    fn confined_actors_admit_supplied_fs_reads_and_errno_classification() {
        let source = "
import std.fs;
import std.net;

#[confined]
actor Reader {
    let source: fs.ReadFile;
    receive fn read() -> Result<bytes, fs.IoError> {
        source.read()
    }
}

#[confined]
actor Copier {
    let input: fs.ReadDir;
    receive fn copy(path: string) -> Result<bytes, fs.IoError> {
        input.read(path)
    }
}

#[confined]
fn classify_codes() {
    let _ = fs.io_error_from_errno(2);
    let _ = net.net_error_from_errno(111);
}

fn main() {}
";
        check_source(source, HostAdmission::ProcessEntry).unwrap();
    }
}
