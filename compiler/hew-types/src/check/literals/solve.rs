//! Solve numeric relations after ordinary type equality has been collected.
//! A scalar read can widen, while an operator computes at its inputs' common
//! width. Keeping these as distinct edges prevents an operator from equating
//! two mutable bindings or selecting the width of a nested operation.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::VecDeque;

use super::{
    narrowest, widens_to, widest, Checker, NumericSite, SpanKey, Ty, TypeErrorKind, TypeVar,
};

/// A member used before the provider of its receiver has selected a shape.
#[derive(Clone, Debug)]
pub(super) enum Member {
    Field(String),
    Method {
        name: String,
        required: Option<crate::DefId>,
        arguments: Vec<Ty>,
        parameter: Option<(usize, Option<String>)>,
    },
}

impl Member {
    fn value(&self, checker: &mut Checker, receiver: &Ty) -> Option<Ty> {
        match self {
            Self::Field(name) => match receiver {
                Ty::Tuple(items) => items.get(name.parse::<usize>().ok()?).cloned(),
                ty => checker.project_named_field(ty, name),
            },
            Self::Method {
                name,
                required,
                arguments,
                parameter,
            } => {
                let selected = if let Some(trait_id) = required {
                    checker.select_trait_method_by_name(receiver, *trait_id, name)
                } else {
                    checker.select_method(receiver, name)
                };
                let super::super::dispatch_table::MethodSelection::Unique(
                    _,
                    declaration,
                    impl_arguments,
                ) = selected
                else {
                    return None;
                };
                let sig = checker.selected_dot_method_sig(
                    receiver,
                    declaration,
                    impl_arguments.as_deref(),
                )?;
                let ty = if let Some((pos, label)) = parameter {
                    let slot = label.as_ref().map_or(Some(*pos), |name| {
                        Checker::named_parameter_slot(&sig.param_names, name)
                    })?;
                    sig.params.get(slot)?.ty.clone()
                } else {
                    sig.return_type
                };
                let params = sig
                    .type_params
                    .iter()
                    .copied()
                    .zip(arguments.iter().cloned())
                    .collect();
                let ty = checker.project_assoc_types(&ty.substitute_type_params_parallel(&params));
                (!ty.has_type_parameters() && !ty.has_inference_var()).then_some(ty)
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(super) enum Relation {
    Index {
        operand: Ty,
        binding: bool,
        site: NumericSite,
    },
    Member {
        receiver: Ty,
        member: Member,
        result: Ty,
        site: NumericSite,
    },
    Required {
        operand: Ty,
        expected: Ty,
        site: NumericSite,
    },
    Read {
        binding: Ty,
        operand: Ty,
        site: NumericSite,
    },
    Operator {
        operands: Vec<(Ty, SpanKey, bool)>,
        result: Ty,
        integer: bool,
        site: NumericSite,
    },
    Instance {
        declaration: Ty,
        result: Ty,
        arguments: Vec<(Ty, Ty)>,
        site: NumericSite,
    },
    Dispatch {
        receivers: Vec<Ty>,
        result: Ty,
        choices: Vec<(Vec<Ty>, Ty)>,
        site: NumericSite,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Strength {
    Default,
    Context,
    Peer,
    Required,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct Choice {
    ty: Ty,
    strength: Strength,
}

#[derive(Default, Clone, PartialEq, Eq, Hash)]
struct State {
    request: Option<Choice>,
    computed: Option<Choice>,
    value: Option<Choice>,
    /// Distinct incoming read widths and their multiplicities. A binding can
    /// exclude its own vote without scanning the other bindings sharing this
    /// operand (for example, all the arguments of one generic parameter).
    reads: Vec<(Choice, usize)>,
}

#[derive(Default)]
struct Node {
    var: Option<TypeVar>,
    fixed: Option<Ty>,
    default: Option<Ty>,
    integer: bool,
    incident: Vec<usize>,
    state: State,
}

impl Node {
    fn choose(
        &self,
        mut requests: Vec<Choice>,
        calculated: &[Choice],
        borrowed: Vec<Choice>,
        defaults: bool,
    ) -> State {
        if self.integer && self.var.is_some() {
            requests.retain(|v| !v.ty.is_float());
        }
        if !self.integer && self.default.as_ref().is_some_and(Ty::is_float) {
            requests.retain(|v| !v.ty.is_integer());
        }
        if borrowed
            .iter()
            .any(|choice| choice.ty.has_type_parameters())
        {
            requests.retain(|choice| choice.strength > Strength::Context);
        }
        let request = preferred(&requests);
        let computed = common(calculated);
        let value = computed
            .clone()
            .or_else(|| request.clone())
            .or_else(|| common(&borrowed))
            .or_else(|| {
                defaults
                    .then(|| {
                        self.integer
                            .then_some(Ty::I64)
                            .or_else(|| self.default.clone())
                            .map(|ty| Choice {
                                ty,
                                strength: Strength::Default,
                            })
                    })
                    .flatten()
            });
        let mut reads: Vec<(Choice, usize)> = Vec::new();
        for vote in borrowed {
            if let Some((_, count)) = reads.iter_mut().find(|(ty, _)| ty == &vote) {
                *count += 1;
            } else {
                reads.push((vote, 1));
            }
        }
        State {
            request,
            computed,
            value,
            reads,
        }
    }
}

enum Edge {
    Index {
        operand: usize,
        binding: bool,
    },
    Member {
        receiver: usize,
        member: Member,
        result: usize,
    },
    Required {
        operand: usize,
        expected: Ty,
    },
    Read {
        binding: usize,
        operand: usize,
    },
    Operator {
        inputs: Vec<(usize, SpanKey, bool)>,
        result: usize,
    },
    Instance {
        declaration: usize,
        result: usize,
        arguments: Vec<(Ty, usize)>,
    },
    Dispatch {
        receivers: Vec<usize>,
        result: usize,
        choices: Vec<(Vec<Ty>, Ty)>,
    },
}

struct LocatedEdge {
    edge: Edge,
    site: NumericSite,
}

impl Edge {
    fn each(&self, mut f: impl FnMut(usize)) {
        match self {
            Self::Member {
                receiver, result, ..
            } => {
                f(*receiver);
                f(*result);
            }
            Self::Index { operand, .. } | Self::Required { operand, .. } => f(*operand),
            Self::Read { binding, operand } => {
                f(*binding);
                f(*operand);
            }
            Self::Operator { inputs, result } => {
                for (id, _, _) in inputs {
                    f(*id);
                }
                f(*result);
            }
            Self::Instance {
                declaration,
                result,
                arguments,
            } => {
                f(*declaration);
                f(*result);
                for (_, argument) in arguments {
                    f(*argument);
                }
            }
            Self::Dispatch {
                receivers, result, ..
            } => {
                for rx in receivers {
                    f(*rx);
                }
                f(*result);
            }
        }
    }
}

/// A cyclic component can still yield a more specific mismatch at its
/// equality or conversion site. Keep the selecting call as a related note.
pub(super) struct Cycle {
    selection: NumericSite,
    sites: Vec<NumericSite>,
}

impl Cycle {
    pub(super) fn report(self, checker: &mut Checker) {
        let message = "literal widths depend cyclically on this method selection; add a numeric type annotation";
        if let Some(error) = checker.errors.iter_mut().find(|error| {
            matches!(error.kind, TypeErrorKind::Mismatch { .. })
                && self.sites.iter().any(|site| {
                    error.source_module == site.module
                        && error.span == (site.key.start..site.key.end)
                })
        }) {
            error.notes.push((
                self.selection.key.start..self.selection.key.end,
                message.to_owned(),
                self.selection.module,
            ));
        } else {
            self.selection
                .error(checker, TypeErrorKind::InferenceFailed, message.to_owned());
        }
    }
}

#[derive(Default)]
pub(super) struct Graph {
    vars: HashMap<TypeVar, usize>,
    constants: HashMap<Ty, usize>,
    nodes: Vec<Node>,
    edges: Vec<LocatedEdge>,
}

impl Graph {
    fn node(&mut self, checker: &Checker, ty: &Ty) -> usize {
        let mut last = ty;
        let mut default = None;
        while let Some(var) = last.literal_var().or(match last {
            Ty::Var(v) => Some(*v),
            _ => None,
        }) {
            if last.is_numeric_literal() {
                default = Some(last.materialize_literal_defaults());
            }
            let next = checker.subst.lookup(var);
            if let Some(next) =
                next.filter(|next| next.is_numeric_literal() || matches!(next, Ty::Var(_)))
            {
                last = next;
                continue;
            }
            if let Some(&id) = self.vars.get(&var) {
                // A bare alias may have visited this representative before
                // the literal carrying its default.
                if self.nodes[id].default.is_none() || default == Some(Ty::F64) {
                    self.nodes[id].default = default;
                }
                return id;
            }
            let id = self.nodes.len();
            self.vars.insert(var, id);
            self.nodes.push(Node {
                var: Some(var),
                fixed: next.cloned(),
                default,
                ..Node::default()
            });
            return id;
        }
        if let Some(&id) = self.constants.get(last) {
            return id;
        }
        let id = self.nodes.len();
        self.constants.insert(last.clone(), id);
        self.nodes.push(Node {
            fixed: Some(last.clone()),
            ..Node::default()
        });
        id
    }

    pub(super) fn integer(&mut self, checker: &Checker, ty: &Ty) {
        let id = self.node(checker, ty);
        self.nodes[id].integer = true;
    }

    fn operator_edge(
        &mut self,
        checker: &Checker,
        operands: Vec<(Ty, SpanKey, bool)>,
        result: &Ty,
        integer: bool,
    ) -> Edge {
        let inputs = operands
            .into_iter()
            .map(|(ty, key, widens)| {
                let id = self.node(checker, &ty);
                self.nodes[id].integer |= integer;
                (id, key, widens)
            })
            .collect();
        let result = self.node(checker, result);
        self.nodes[result].integer |= integer;
        Edge::Operator { inputs, result }
    }

    pub(super) fn add(&mut self, checker: &Checker, relation: Relation) {
        let (edge, site) = match relation {
            Relation::Index {
                operand,
                binding,
                site,
            } => {
                let operand = self.node(checker, &operand);
                self.nodes[operand].integer = true;
                (Edge::Index { operand, binding }, site)
            }

            Relation::Member {
                receiver,
                member,
                result,
                site,
            } => (
                Edge::Member {
                    receiver: self.node(checker, &receiver),
                    member,
                    result: self.node(checker, &result),
                },
                site,
            ),

            Relation::Required {
                operand,
                expected,
                site,
            } => (
                Edge::Required {
                    operand: self.node(checker, &operand),
                    expected,
                },
                site,
            ),
            Relation::Read {
                binding,
                operand,
                site,
            } => (
                Edge::Read {
                    binding: self.node(checker, &binding),
                    operand: self.node(checker, &operand),
                },
                site,
            ),
            Relation::Operator {
                operands,
                result,
                integer,
                site,
            } => (
                self.operator_edge(checker, operands, &result, integer),
                site,
            ),
            Relation::Instance {
                declaration,
                result,
                arguments,
                site,
            } => (
                Edge::Instance {
                    declaration: self.node(checker, &declaration),
                    result: self.node(checker, &result),
                    arguments: arguments
                        .into_iter()
                        .map(|(parameter, argument)| (parameter, self.node(checker, &argument)))
                        .collect(),
                },
                site,
            ),
            Relation::Dispatch {
                receivers,
                result,
                choices,
                site,
            } => (
                Edge::Dispatch {
                    receivers: receivers.iter().map(|rx| self.node(checker, rx)).collect(),
                    result: self.node(checker, &result),
                    choices,
                },
                site,
            ),
        };
        let index = self.edges.len();
        edge.each(|id| {
            if self.nodes[id].incident.last() != Some(&index) {
                self.nodes[id].incident.push(index);
            }
        });
        self.edges.push(LocatedEdge { edge, site });
    }

    fn read_votes(
        &self,
        id: usize,
        binding: usize,
        operand: usize,
        requests: &mut Vec<Choice>,
        borrowed: &mut Vec<Choice>,
    ) {
        if id == binding {
            let target = &self.nodes[operand];
            if let Some(ty) = &target.fixed {
                requests.push(Choice {
                    ty: ty.clone(),
                    strength: Strength::Required,
                });
            }
            if let Some(choice) = target
                .state
                .request
                .as_ref()
                .filter(|choice| choice.strength >= Strength::Context)
            {
                requests.push(choice.clone());
            }
            if let Some(choice) = &target.state.computed {
                requests.push(Choice {
                    ty: choice.ty.clone(),
                    strength: Strength::Required,
                });
            }
            for (other, count) in &target.state.reads {
                if *count > 1 || Some(other) != self.nodes[id].state.value.as_ref() {
                    requests.push(Choice {
                        ty: other.ty.clone(),
                        strength: other.strength.min(Strength::Peer),
                    });
                }
            }
        }
        if id == operand {
            borrowed.extend(self.nodes[binding].state.value.clone());
        }
    }

    fn operator_votes(
        &self,
        id: usize,
        inputs: &[(usize, SpanKey, bool)],
        result: usize,
        requests: &mut Vec<Choice>,
        calculated: &mut Vec<Choice>,
    ) {
        if inputs.iter().any(|(input, _, _)| *input == id) {
            for (input, _, _) in inputs {
                if *input != id {
                    peer(self.nodes[*input].state.value.as_ref(), requests);
                }
            }
            if let Some(request) = &self.nodes[result].state.request {
                requests.push(Choice {
                    ty: request.ty.clone(),
                    strength: Strength::Context,
                });
            }
        }
        if id == result {
            let values: Vec<_> = inputs
                .iter()
                .filter_map(|(input, _, _)| self.nodes[*input].state.value.clone())
                .collect();
            if let Some(choice) = common(&values) {
                calculated.push(choice);
            }
        }
    }

    fn votes(&self, checker: &mut Checker, id: usize, defaults: bool) -> State {
        let node = &self.nodes[id];
        let mut requests = Vec::new();
        let mut calculated = Vec::new();
        let mut borrowed = Vec::new();
        if let Some(ty) = &node.fixed {
            requests.push(Choice {
                ty: ty.clone(),
                strength: Strength::Required,
            });
        }
        for edge in &node.incident {
            match &self.edges[*edge].edge {
                Edge::Required { expected, .. } => requests.push(Choice {
                    ty: expected.clone(),
                    strength: Strength::Required,
                }),
                Edge::Read { binding, operand } => {
                    self.read_votes(id, *binding, *operand, &mut requests, &mut borrowed);
                }
                Edge::Operator { inputs, result } => {
                    self.operator_votes(id, inputs, *result, &mut requests, &mut calculated);
                }
                Edge::Instance {
                    declaration,
                    result,
                    arguments,
                } => {
                    // A generic body's inferred result may still be a read of
                    // a binding. Its lexical parameter always wins over the
                    // instantiated caller's concrete result context.
                    let definition = &self.nodes[*declaration];
                    let parameter = definition
                        .state
                        .value
                        .as_ref()
                        .and_then(|choice| arguments.iter().find(|(ty, _)| *ty == choice.ty));
                    if id == *result {
                        let width = parameter.map_or(&definition.state.value, |(_, argument)| {
                            &self.nodes[*argument].state.value
                        });
                        calculated.extend(width.clone());
                    }
                    if id == *declaration && parameter.is_none() {
                        if let Some(choice) = &self.nodes[*result].state.request {
                            requests.push(Choice {
                                ty: choice.ty.clone(),
                                strength: Strength::Context,
                            });
                        }
                    }
                    if parameter.is_some_and(|(_, argument)| *argument == id) {
                        requests.extend(self.nodes[*result].state.request.clone());
                    }
                }
                Edge::Member {
                    receiver,
                    member,
                    result,
                } if id == *result => {
                    if let Some(owner) = &self.nodes[*receiver].state.value {
                        let ty = member.value(checker, &owner.ty);
                        if let Some(ty) = ty {
                            calculated.push(Choice {
                                ty,
                                strength: Strength::Required,
                            });
                        }
                    }
                }
                Edge::Dispatch {
                    receivers,
                    result,
                    choices,
                } if id == *result => {
                    if let Some((_, ty)) = choices.iter().find(|(keys, _)| {
                        receivers.iter().zip(keys).all(|(&rx, key)| {
                            self.nodes[rx]
                                .state
                                .value
                                .as_ref()
                                .is_some_and(|choice| choice.ty == *key)
                        })
                    }) {
                        calculated.push(Choice {
                            ty: ty.clone(),
                            strength: Strength::Required,
                        });
                    }
                }
                Edge::Index { .. } | Edge::Member { .. } | Edge::Dispatch { .. } => {}
            }
        }
        node.choose(requests, &calculated, borrowed, defaults)
    }

    /// Variables connected through fixed concrete types remain independent.
    fn component(&self, start: usize) -> Vec<usize> {
        let mut seen = HashSet::from_iter([start]);
        let mut nodes = vec![start];
        let mut i = 0;
        while i < nodes.len() {
            for index in &self.nodes[nodes[i]].incident {
                self.edges[*index].edge.each(|id| {
                    if self.nodes[id].var.is_some() && seen.insert(id) {
                        nodes.push(id);
                    }
                });
            }
            i += 1;
        }
        nodes.sort_unstable();
        nodes
    }

    fn propagate(
        &mut self,
        checker: &mut Checker,
        defaults: bool,
        failed: &mut [bool],
        cycles: &mut Vec<Cycle>,
    ) {
        let mut queue: VecDeque<_> = (0..self.nodes.len()).collect();
        let mut queued = vec![true; self.nodes.len()];
        let mut visits = vec![0usize; self.nodes.len()];
        let mut configurations = HashSet::default();
        while let Some(id) = queue.pop_front() {
            queued[id] = false;
            if failed[id] {
                continue;
            }
            let state = self.votes(checker, id, defaults);
            if self.nodes[id].state == state {
                continue;
            }
            visits[id] += 1;
            // An oscillating associated type can change a receiver that selects
            // that same associated type. A high visit count only enables cycle
            // detection. Reject only a repeated state AND worklist, which prove
            // deterministic propagation cannot reach a fixed point.
            if visits[id] > 16 && self.nodes[id].var.is_some() {
                let component = self.component(id);
                let states: Vec<_> = component
                    .iter()
                    .map(|&i| self.nodes[i].state.clone())
                    .collect();
                let pending: Vec<_> = queue
                    .iter()
                    .copied()
                    .filter(|i| component.binary_search(i).is_ok())
                    .collect();
                if !configurations.insert((id, states, pending)) {
                    let site = component
                        .iter()
                        .flat_map(|&i| &self.nodes[i].incident)
                        .map(|&i| &self.edges[i])
                        .find(|edge| matches!(edge.edge, Edge::Dispatch { .. }))
                        .or_else(|| self.nodes[id].incident.first().map(|&i| &self.edges[i]));
                    if let Some(edge) = site {
                        cycles.push(Cycle {
                            selection: edge.site.clone(),
                            sites: component
                                .iter()
                                .flat_map(|&i| &self.nodes[i].incident)
                                .map(|&i| self.edges[i].site.clone())
                                .collect(),
                        });
                    }
                    for i in component {
                        failed[i] = true;
                    }
                    continue;
                }
            }
            self.nodes[id].state = state;
            for &idx in &self.nodes[id].incident {
                self.edges[idx].edge.each(|next| {
                    if !queued[next] && !failed[next] && self.nodes[next].var.is_some() {
                        queued[next] = true;
                        queue.push_back(next);
                    }
                });
            }
        }
    }

    fn propagate_integer_class(&mut self) {
        // A class restriction on a read applies to the scalar value it reads.
        // Propagate through width-preserving operations before considering
        // any float context, independently of source order.
        let mut integers: VecDeque<_> = self
            .nodes
            .iter()
            .enumerate()
            .filter(|(_, n)| n.integer)
            .map(|(i, _)| i)
            .collect();
        while let Some(id) = integers.pop_front() {
            let incident = self.nodes[id].incident.clone();
            for e in incident {
                let mut mark = |next: usize| {
                    if !self.nodes[next].integer {
                        self.nodes[next].integer = true;
                        integers.push_back(next);
                    }
                };
                match &self.edges[e].edge {
                    Edge::Read { binding, operand } if *operand == id => mark(*binding),
                    Edge::Operator { inputs, result } if *result == id => {
                        for (input, _, _) in inputs {
                            mark(*input);
                        }
                    }
                    _ => {}
                }
            }
        }
    }

    pub(super) fn settle(mut self, checker: &mut Checker) -> Vec<Cycle> {
        self.propagate_integer_class();
        let mut failed = vec![false; self.nodes.len()];
        let mut cycles = Vec::new();
        self.propagate(checker, false, &mut failed, &mut cycles);
        self.propagate(checker, true, &mut failed, &mut cycles);
        for node in &self.nodes {
            if let (Some(var), Some(value)) = (node.var, &node.state.value) {
                if let Some(required) = &node.fixed {
                    let has_located_requirement = node.incident.iter().any(|index|
                        matches!(&self.edges[*index].edge, Edge::Required { expected, .. } if expected == required)
                    );
                    if !has_located_requirement
                        && !matches!(required, Ty::Error)
                        && value.ty != *required
                    {
                        if let Some(site) = node
                            .incident
                            .iter()
                            .map(|i| &self.edges[*i])
                            .find_map(|e| match &e.edge {
                                Edge::Operator { result, .. }
                                | Edge::Member { result, .. }
                                | Edge::Instance { result, .. }
                                | Edge::Dispatch { result, .. }
                                    if self.nodes[*result].var == Some(var) =>
                                {
                                    Some(&e.site)
                                }
                                _ => None,
                            })
                            .or_else(|| node.incident.first().map(|i| &self.edges[*i].site))
                        {
                            site.mismatch(checker, &value.ty, required);
                        }
                    }
                }
                let _ = checker.subst.insert(var, &value.ty);
            }
        }
        self.check_conversions(checker);
        cycles
    }

    /// The use of `node` that requires its settled width `ty`, other than the
    /// edges in `skip` that lead to the refusal: a located requirement on
    /// it, a read of it into that width, or an operator it meets a peer of
    /// that width in. The first in source order is chosen, so the answer
    /// does not depend on the order the uses were checked in.
    fn settling_use(&self, node: usize, ty: &Ty, skip: &[usize]) -> Option<&NumericSite> {
        let settled = |id: usize| {
            self.nodes[id]
                .state
                .value
                .as_ref()
                .is_some_and(|choice| choice.ty == *ty)
        };
        self.nodes[node]
            .incident
            .iter()
            .filter(|index| !skip.contains(index))
            .map(|&index| &self.edges[index])
            .filter(|located| match &located.edge {
                Edge::Required { operand, expected } => *operand == node && expected == ty,
                Edge::Read { binding, operand } => *binding == node && settled(*operand),
                Edge::Operator { inputs, result } => {
                    inputs.iter().any(|(input, _, _)| *input == node) && settled(*result)
                }
                _ => false,
            })
            .map(|located| &located.site)
            .min_by(|a, b| {
                (&a.module, a.key.start, a.key.end).cmp(&(&b.module, b.key.start, b.key.end))
            })
    }

    /// Where the operator edge `skip` took its width `ty` when its input
    /// `failed` cannot: another input of that width, through the binding it
    /// reads when it is a read. That input's own read is not the answer.
    fn operator_settling_use(
        &self,
        inputs: &[(usize, SpanKey, bool)],
        failed: usize,
        ty: &Ty,
        skip: usize,
    ) -> Option<&NumericSite> {
        inputs
            .iter()
            .filter(|(input, _, _)| {
                *input != failed
                    && self.nodes[*input]
                        .state
                        .value
                        .as_ref()
                        .is_some_and(|choice| choice.ty == *ty)
            })
            .find_map(|(input, key, _)| {
                let source = self.nodes[*input]
                    .incident
                    .iter()
                    .find_map(|&index| match &self.edges[index].edge {
                        Edge::Read { binding, operand } if operand == input => Some(*binding),
                        _ => None,
                    })
                    .unwrap_or(*input);
                let mut skipped = vec![skip];
                skipped.extend(
                    self.nodes[source]
                        .incident
                        .iter()
                        .copied()
                        .filter(|&index| {
                            matches!(self.edges[index].edge, Edge::Read { .. })
                                && self.edges[index].site.key == *key
                        }),
                );
                self.settling_use(source, ty, &skipped)
            })
    }

    fn check_conversions(&self, checker: &mut Checker) {
        for (index, edge) in self.edges.iter().enumerate() {
            match &edge.edge {
                Edge::Index { operand, binding } => {
                    let Some(index) = &self.nodes[*operand].state.value else {
                        continue;
                    };
                    if index.ty == Ty::I64 {
                        continue;
                    }
                    if super::is_narrower_signed_int(&index.ty)
                        || (*binding && widens_to(&index.ty, &Ty::I64))
                    {
                        checker
                            .numeric_operand_coercions
                            .insert(edge.site.key.clone(), Ty::I64);
                    } else {
                        edge.site.mismatch(checker, &index.ty, &Ty::I64);
                    }
                }
                Edge::Required { operand, expected } => {
                    if let Some(chosen) = &self.nodes[*operand].state.value {
                        if chosen.ty != *expected {
                            let settled_by = self
                                .settling_use(*operand, &chosen.ty, &[index])
                                .map(|site| (site, &chosen.ty));
                            edge.site
                                .mismatch_settled_by(checker, &chosen.ty, expected, settled_by);
                        }
                    }
                }
                Edge::Read { binding, operand } => {
                    let (Some(from), Some(to)) = (
                        &self.nodes[*binding].state.value,
                        &self.nodes[*operand].state.value,
                    ) else {
                        continue;
                    };
                    if from.ty == to.ty {
                        continue;
                    }
                    if widens_to(&from.ty, &to.ty) {
                        checker
                            .numeric_operand_coercions
                            .insert(edge.site.key.clone(), to.ty.clone());
                    } else {
                        let settled_by = self
                            .settling_use(*binding, &from.ty, &[index])
                            .map(|site| (site, &from.ty));
                        edge.site
                            .mismatch_settled_by(checker, &from.ty, &to.ty, settled_by);
                    }
                }
                Edge::Operator { inputs, result } => {
                    let Some(target) = &self.nodes[*result].state.value else {
                        continue;
                    };
                    for (id, key, binding) in inputs {
                        let Some(from) = &self.nodes[*id].state.value else {
                            continue;
                        };
                        if from.ty == target.ty {
                            continue;
                        }
                        let ordinary = super::super::coerce::common_integer_type(
                            &from.ty,
                            &target.ty,
                            checker.pointer_width(),
                        )
                        .as_ref()
                            == Some(&target.ty)
                            || (from.ty.is_float() && target.ty == Ty::F64);
                        if ordinary || (*binding && widens_to(&from.ty, &target.ty)) {
                            checker
                                .numeric_operand_coercions
                                .insert(key.clone(), target.ty.clone());
                        } else {
                            let settled_by = self
                                .operator_settling_use(inputs, *id, &target.ty, index)
                                .map(|site| (site, &target.ty));
                            edge.site
                                .mismatch_settled_by(checker, &from.ty, &target.ty, settled_by);
                            break;
                        }
                    }
                }
                Edge::Member { .. } | Edge::Dispatch { .. } | Edge::Instance { .. } => {}
            }
        }
    }
}

fn peer(value: Option<&Choice>, requests: &mut Vec<Choice>) {
    if let Some(value) = value {
        requests.push(Choice {
            ty: value.ty.clone(),
            strength: value.strength.min(Strength::Peer),
        });
    }
}

/// Conflicting requirements still need a stable recovery type so subsequent
/// diagnostics and editor facts do not change when statements move. Integer
/// requirements take precedence over incompatible float uses. A float peer
/// can supply the arithmetic class when an integer-spelled literal is open.
fn recovery_width(types: &[Ty], prefer_integer: bool) -> Option<Ty> {
    types
        .iter()
        .min_by_key(|ty| {
            let preferred_class = if prefer_integer {
                ty.is_integer()
            } else {
                ty.is_float()
            };
            (!preferred_class, ty.user_facing().to_string())
        })
        .cloned()
}

fn preferred(values: &[Choice]) -> Option<Choice> {
    let strength = values.iter().map(|v| v.strength).max()?;
    let types: Vec<_> = values
        .iter()
        .filter(|v| v.strength == strength)
        .map(|v| v.ty.clone())
        .collect();
    let ty = if strength == Strength::Required {
        narrowest(&types)
    } else {
        widest(&types)
    }
    .or_else(|| recovery_width(&types, strength == Strength::Required))?;
    Some(Choice { ty, strength })
}

fn common(values: &[Choice]) -> Option<Choice> {
    let strength = values.iter().map(|v| v.strength).max()?;
    let types: Vec<_> = values.iter().map(|v| v.ty.clone()).collect();
    let ty = widest(&types).or_else(|| recovery_width(&types, false))?;
    Some(Choice { ty, strength })
}
