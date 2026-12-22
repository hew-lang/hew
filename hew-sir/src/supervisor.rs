//! Supervisor declarations: restart policy, budget and the child roles the
//! supervisor owns.
//!
//! A supervisor is a nominal with no value members; values name its incarnation
//! through its own type `S`, including a stable declared role. Every child
//! is reconstructed from its declaration and the
//! supervisor's config on each incarnation through a verified spawn callable,
//! so restart never preserves mutable state.

use hew_types::{DefId, ResolvedTy};

use crate::{ActorId, CallableId, SemModule};

/// Identity of one demanded supervisor declaration in this semantic module.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SupervisorId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemRestartStrategy {
    OneForOne,
    OneForAll,
    RestForOne,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemRestartPolicy {
    Permanent,
    Transient,
    Temporary,
}

/// What occupies one supervised role.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemSupervisedRole {
    Actor(ActorId),
    Supervisor(SupervisorId),
}

/// Checked source of a child's bound on its stop.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemStopDeadline {
    /// `stop: none`, or no `stop:` clause: the stop takes as long as it needs.
    Unbounded,
    /// A non-negative duration literal, in nanoseconds.
    Literal(i64),
    /// A duration callable over borrowed config, evaluated once at
    /// construction. A negative result is a bound already passed: `0s`.
    Evaluated(CallableId),
}

/// A singleton or set at one sibling position.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemSupervisorChild {
    pub name: String,
    /// Checker-resolved sibling declaration identities required for construction.
    pub dependencies: Vec<usize>,
    pub role: SemSupervisedRole,
    pub restart: SemRestartPolicy,
    pub stop_deadline: SemStopDeadline,
    pub is_set: bool,
    pub count: Option<CallableId>,
    pub max: Option<CallableId>,
    /// The child's own checked restart policy, replacing the supervisor's.
    pub backoff: Option<CallableId>,
    /// `fn(supervisor, config...) -> handle`: evaluates the declared init arguments against
    /// the supervisor's config and spawns one incarnation. The supervisor calls
    /// it for the initial spawn and for every restart.
    pub spawn: Option<CallableId>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemSupervisor {
    pub id: SupervisorId,
    pub declaration: DefId,
    pub handle_ty: ResolvedTy,
    /// Outer-to-inner supervisor interceptors specialized into this instance.
    pub interceptor_chain: Vec<ResolvedTy>,
    /// Construction-time config parameters in declaration order; the spawn
    /// callables borrow them.
    pub config: Vec<ResolvedTy>,
    pub strategy: SemRestartStrategy,
    pub max_restarts: hew_hir::node::SupervisorBound<CallableId>,
    pub window_ns: hew_hir::node::SupervisorBound<CallableId>,
    /// The checked construction expression and its ordinary policy value type.
    pub backoff: Option<CallableId>,
    pub children: Vec<SemSupervisorChild>,
    pub startup_order: Vec<usize>,
}

impl SemModule {
    #[must_use]
    pub fn supervisor(&self, id: SupervisorId) -> Option<&SemSupervisor> {
        self.supervisors
            .get(id.0 as usize)
            .filter(|supervisor| supervisor.id == id)
    }
}

impl SemSupervisor {
    /// The stable role a lookup produces, for either child kind.
    pub(crate) fn child_handle_ty(
        &self,
        child: usize,
        actors: &[crate::SemActor],
        supervisors: &[SemSupervisor],
    ) -> Result<ResolvedTy, String> {
        match self
            .children
            .get(child)
            .ok_or("supervisor child slot is out of range")?
            .role
        {
            SemSupervisedRole::Actor(id) => actors
                .get(id.0 as usize)
                .filter(|actor| actor.id == id)
                .map(|actor| actor.handle_ty.clone())
                .ok_or_else(|| "supervised actor role has no descriptor".into()),
            SemSupervisedRole::Supervisor(id) => supervisors
                .get(id.0 as usize)
                .filter(|supervisor| supervisor.id == id)
                .map(|supervisor| supervisor.handle_ty.clone())
                .ok_or_else(|| "nested supervisor role has no descriptor".into()),
        }
    }

    pub(crate) fn children_ty(
        &self,
        child: usize,
        actors: &[crate::SemActor],
        supervisors: &[Self],
    ) -> Result<ResolvedTy, String> {
        if !self.children.get(child).is_some_and(|decl| decl.is_set) {
            return Err("children handle requires a set declaration".into());
        }
        let member = self.child_handle_ty(child, actors, supervisors)?;
        Ok(ResolvedTy::named_builtin(
            hew_types::BuiltinType::Children,
            vec![member],
        ))
    }

    fn validate_startup_order(&self) -> Result<(), String> {
        let mut order = self.startup_order.clone();
        order.sort_unstable();
        if order != (0..self.children.len()).collect::<Vec<_>>() {
            return Err("supervisor startup order is not a declaration permutation".into());
        }
        for (index, child) in self.children.iter().enumerate() {
            let after = self
                .startup_order
                .iter()
                .position(|child| *child == index)
                .ok_or("dependent is absent from startup order")?;
            for sibling in &child.dependencies {
                let before = self
                    .startup_order
                    .iter()
                    .position(|child| child == sibling)
                    .ok_or("wired sibling is absent from startup order")?;
                if before >= after {
                    return Err(
                        "supervisor startup order constructs a dependent before its sibling".into(),
                    );
                }
            }
        }
        Ok(())
    }

    /// The policy that governs one child's restart delay: its own `backoff:`
    /// clause, otherwise the supervisor's. `None` restarts without delay.
    #[must_use]
    pub fn child_backoff(&self, child: usize) -> Option<CallableId> {
        self.children
            .get(child)
            .and_then(|declared| declared.backoff)
            .or(self.backoff)
    }

    /// Children whose construction transfers an evaluated delay policy, in
    /// declaration order. Each contributes an `(initial, maximum)` pair of
    /// spawn arguments after the config.
    pub fn backoff_children(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.children.len()).filter(|&child| self.child_backoff(child).is_some())
    }

    /// Children whose construction transfers an evaluated stop bound, in
    /// declaration order. Each contributes one duration spawn argument after
    /// the delay policies.
    pub fn stop_bound_children(&self) -> impl Iterator<Item = (usize, CallableId)> + '_ {
        self.children
            .iter()
            .enumerate()
            .filter_map(|(index, child)| match child.stop_deadline {
                SemStopDeadline::Evaluated(callable) => Some((index, callable)),
                SemStopDeadline::Unbounded | SemStopDeadline::Literal(_) => None,
            })
    }

    /// Whether `callable` is a direct body over this supervisor's config, lent
    /// to it rather than consumed.
    fn evaluates_config(&self, callable: &crate::SemCallable) -> bool {
        callable.kind == crate::SemCallableKind::HewDirect
            && callable.signature.params.len() == self.config.len()
            && callable
                .signature
                .params
                .iter()
                .zip(&self.config)
                .all(|(param, ty)| {
                    param.ty == *ty
                        && matches!(
                            param.passing,
                            crate::SemParamPassing::ReadOnly | crate::SemParamPassing::Borrow
                        )
                })
    }

    fn validate_stop_bounds(&self, module: &SemModule) -> Result<(), String> {
        for child in &self.children {
            match child.stop_deadline {
                SemStopDeadline::Unbounded => {}
                SemStopDeadline::Literal(ns) if ns >= 0 => {}
                SemStopDeadline::Literal(_) => {
                    return Err("a literal stop bound is negative".into());
                }
                SemStopDeadline::Evaluated(bound) => {
                    let callable = module
                        .callable(bound)
                        .ok_or("stop bound has no configuration callable")?;
                    if !self.evaluates_config(callable)
                        || callable.signature.return_ty != ResolvedTy::Duration
                    {
                        return Err(
                            "stop bound callable differs from its config or duration result".into(),
                        );
                    }
                }
            }
        }
        Ok(())
    }

    fn validate_backoff(&self, module: &SemModule) -> Result<(), String> {
        for backoff in self
            .backoff
            .into_iter()
            .chain(self.children.iter().filter_map(|child| child.backoff))
        {
            let callable = module
                .callable(backoff)
                .ok_or("backoff has no configuration callable")?;
            let shape = module
                .aggregate_shape_for_type(&callable.signature.return_ty)
                .ok_or("backoff configuration has no ordinary record shape")?;
            if !self.evaluates_config(callable)
                || shape.fields.len() != 2
                || shape
                    .fields
                    .iter()
                    .any(|field| field.ty != ResolvedTy::Duration)
            {
                return Err(
                    "backoff configuration differs from its checked config and duration fields"
                        .into(),
                );
            }
        }
        Ok(())
    }

    /// Structural invariant of SIR's supervisor table: the nested supervisor
    /// descriptor graph reachable from `self` must be acyclic so codegen and
    /// bootstrap traversal terminate.
    fn validate_acyclic_descriptors(&self, module: &SemModule) -> Result<(), String> {
        let mut visited = std::collections::BTreeSet::new();
        let mut stack: Vec<SupervisorId> = self
            .children
            .iter()
            .filter_map(|child| match child.role {
                SemSupervisedRole::Supervisor(id) => Some(id),
                SemSupervisedRole::Actor(_) => None,
            })
            .collect();
        while let Some(id) = stack.pop() {
            if id == self.id {
                return Err("supervisor descriptor graph contains a cycle".into());
            }
            if !visited.insert(id) {
                continue;
            }
            if let Some(nested) = module.supervisor(id) {
                for child in &nested.children {
                    if let SemSupervisedRole::Supervisor(next) = child.role {
                        stack.push(next);
                    }
                }
            }
        }
        Ok(())
    }

    pub(crate) fn validate(&self, module: &SemModule) -> Result<(), String> {
        if module.supervisor(self.id) != Some(self) {
            return Err("supervisor descriptor is not at its canonical index".into());
        }
        if !is_actor_handle_ty(&self.handle_ty)
            || declared_handle(&module.defs, &self.handle_ty) != Some(self.declaration)
        {
            return Err("supervisor handle refers to another declaration".into());
        }
        for (bound, ty, minimum) in [
            (self.max_restarts, ResolvedTy::I64, 0),
            (self.window_ns, ResolvedTy::Duration, 1),
        ] {
            use hew_hir::node::SupervisorBound;
            match bound {
                SupervisorBound::Fixed(value) if value >= minimum => {}
                SupervisorBound::Evaluated(id)
                    if module.callable(id).is_some_and(|callable| {
                        self.evaluates_config(callable) && callable.signature.return_ty == ty
                    }) => {}
                _ => return Err("invalid supervisor restart budget".into()),
            }
        }
        self.validate_backoff(module)?;
        self.validate_stop_bounds(module)?;
        self.validate_startup_order()?;
        self.validate_acyclic_descriptors(module)?;
        let mut names = std::collections::BTreeSet::new();
        for (index, child) in self.children.iter().enumerate() {
            if !names.insert(child.name.as_str()) {
                return Err("supervisor child name is repeated".into());
            }
            if child.is_set {
                if !matches!(child.role, SemSupervisedRole::Actor(_))
                    || child.count.is_some() != child.spawn.is_some()
                {
                    return Err(
                        "children set requires an actor and paired count and template".into(),
                    );
                }
            } else if child.count.is_some() || child.max.is_some() || child.spawn.is_none() {
                return Err("singleton requires a constructor and no set size".into());
            }
            self.child_handle_ty(index, &module.actors, &module.supervisors)?;
            let spawned = match child.role {
                SemSupervisedRole::Actor(id) => module.actor(id).map(|actor| &actor.handle_ty),
                SemSupervisedRole::Supervisor(id) => module
                    .supervisor(id)
                    .map(|supervisor| &supervisor.handle_ty),
            }
            .ok_or("supervised role has no descriptor")?;
            for count in child.count.into_iter().chain(child.max) {
                let callable = module.callable(count).ok_or("set size has no callable")?;
                if !self.evaluates_config(callable)
                    || callable.signature.return_ty != ResolvedTy::I64
                {
                    return Err(
                        "set size callable differs from its config or integer result".into(),
                    );
                }
            }
            let Some(spawn) = child.spawn else { continue };
            let callable = module
                .callables
                .iter()
                .find(|callable| callable.id == spawn)
                .ok_or("supervised child has no spawn callable")?;
            if callable.kind != crate::SemCallableKind::HewDirect
                || callable.signature.return_ty != *spawned
                || callable.signature.params.len() != self.config.len() + 1
                || callable.signature.params.first().is_none_or(|param| {
                    param.ty != self.handle_ty || param.passing != crate::SemParamPassing::Consume
                })
                || callable
                    .signature
                    .params
                    .iter()
                    .skip(1)
                    .zip(&self.config)
                    .any(|(param, ty)| {
                        param.ty != *ty
                            || !matches!(
                                param.passing,
                                crate::SemParamPassing::ReadOnly | crate::SemParamPassing::Borrow
                            )
                    })
            {
                return Err(
                    "supervised child spawn callable differs from its config and role".into(),
                );
            }
        }
        Ok(())
    }
}

fn is_actor_handle_ty(ty: &ResolvedTy) -> bool {
    ty.is_actor() || ty.is_builtin(hew_types::BuiltinType::ActorHandle)
}

/// The declaration a direct handle or stable supervisor role names.
pub(crate) fn declared_handle(_defs: &hew_types::DefTable, ty: &ResolvedTy) -> Option<DefId> {
    let instance = crate::actor::local_actor_instance(ty)?;
    Some(instance.nominal.declaration())
}
