//! Shared recursion bookkeeping for concrete value capabilities.

use crate::type_facts::ValueCapability;
use crate::ResolvedTy;
use rustc_hash::FxHashMap as HashMap;

type Key = (ResolvedTy, ValueCapability);

pub(crate) struct CapabilityWalk<R> {
    states: HashMap<Key, State<R>>,
    active: Vec<(Key, Vec<usize>)>,
    completed: Vec<Key>,
    /// The walk only asks whether a type has a capability, so the published
    /// facts of a member answer for it.
    pub(crate) reads_rows: bool,
}

enum State<R> {
    Visiting,
    Complete(R),
}

pub(crate) enum CapabilityVisit<R> {
    Complete(R),
    Recursive,
    Growing,
    Entered(CapabilityEntry),
}

pub(crate) struct CapabilityEntry {
    key: Key,
    completed: usize,
}

impl<R> Default for CapabilityWalk<R> {
    fn default() -> Self {
        Self {
            states: HashMap::default(),
            active: Vec::new(),
            completed: Vec::new(),
            reads_rows: false,
        }
    }
}

impl<R: Clone> CapabilityWalk<R> {
    pub(crate) fn enter(
        &mut self,
        ty: &ResolvedTy,
        capability: ValueCapability,
        structural: bool,
    ) -> CapabilityVisit<R> {
        let key = (ty.clone(), capability);
        match self.states.get(&key) {
            Some(State::Complete(result)) => return CapabilityVisit::Complete(result.clone()),
            Some(State::Visiting) => return CapabilityVisit::Recursive,
            None => {}
        }
        let arg_depths = named_arg_depths(ty);
        if structural && self.grows(ty, &arg_depths, capability) {
            return CapabilityVisit::Growing;
        }
        self.states.insert(key.clone(), State::Visiting);
        self.active.push((key.clone(), arg_depths));
        CapabilityVisit::Entered(CapabilityEntry {
            key,
            completed: self.completed.len(),
        })
    }

    /// A failed result invalidates every nested result that could have relied
    /// on its provisional cycle. Completed independent earlier queries survive.
    pub(crate) fn finish(&mut self, entry: CapabilityEntry, result: R, admitted: bool) {
        let active = self.active.pop();
        debug_assert_eq!(active.as_ref().map(|(key, _)| key), Some(&entry.key));
        if !admitted {
            for dependent in self.completed.drain(entry.completed..) {
                self.states.remove(&dependent);
            }
        }
        self.states
            .insert(entry.key.clone(), State::Complete(result));
        self.completed.push(entry.key);
    }

    fn grows(&self, ty: &ResolvedTy, arg_depths: &[usize], capability: ValueCapability) -> bool {
        let ResolvedTy::Named { head, args, .. } = ty else {
            return false;
        };
        !args.is_empty()
            && self
                .active
                .iter()
                .any(|((previous, operation), previous_depths)| {
                    *operation == capability
                        && matches!(
                            previous,
                            ResolvedTy::Named {
                                head: previous_head,
                                args: previous_args,
                                ..
                            } if previous_head == head
                                && previous_args.len() == args.len()
                                && previous_depths
                                    .iter()
                                    .zip(arg_depths)
                                    .all(|(previous_depth, current_depth)| {
                                        current_depth >= previous_depth
                                    })
                                && previous_args != args
                                && previous_args
                                    .iter()
                                    .zip(args)
                                    .all(|(previous, current)| contains_type(current, previous))
                        )
                })
    }
}

fn named_arg_depths(ty: &ResolvedTy) -> Vec<usize> {
    let ResolvedTy::Named { args, .. } = ty else {
        return Vec::new();
    };
    args.iter().map(type_depth).collect()
}

fn type_depth(ty: &ResolvedTy) -> usize {
    let mut max_depth = 0usize;
    let mut stack = vec![(ty, 0usize)];
    while let Some((node, depth)) = stack.pop() {
        max_depth = max_depth.max(depth);
        let next = depth + 1;
        match node {
            ResolvedTy::Generator {
                yields,
                returns,
                producers,
            } => {
                stack.push((yields, next));
                stack.push((returns, next));
                for producer in producers {
                    stack.extend(producer.arguments.iter().map(|(_, ty)| (ty, next)));
                }
            }
            ResolvedTy::GenericCallable { callable, .. } => {
                if let ResolvedTy::Closure { captures, .. } = callable.callable_body() {
                    stack.extend(captures.iter().map(|capture| (capture, next)));
                }
            }
            ResolvedTy::Tuple(elements) => {
                stack.extend(elements.iter().map(|element| (element, next)));
            }
            ResolvedTy::Array(element, _) | ResolvedTy::Slice(element) => {
                stack.push((element, next));
            }
            ResolvedTy::Named { args, .. } => {
                stack.extend(args.iter().map(|arg| (arg, next)));
            }
            ResolvedTy::Function { params, ret, .. } => {
                stack.extend(params.iter().map(|parameter| (&parameter.ty, next)));
                stack.push((ret, next));
            }
            ResolvedTy::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                stack.extend(params.iter().map(|parameter| (&parameter.ty, next)));
                stack.push((ret, next));
                stack.extend(captures.iter().map(|capture| (capture, next)));
            }
            ResolvedTy::Pointer { pointee, .. } | ResolvedTy::Borrow { pointee } => {
                stack.push((pointee, next));
            }
            ResolvedTy::Task(inner) => stack.push((inner, next)),
            ResolvedTy::TraitObject { traits } => {
                for bound in traits {
                    stack.extend(bound.args.iter().map(|arg| (arg, next)));
                    stack.extend(bound.assoc_bindings.iter().map(|(_, ty)| (ty, next)));
                }
            }
            _ => {}
        }
    }
    max_depth
}

fn contains_type(ty: &ResolvedTy, needle: &ResolvedTy) -> bool {
    let mut pending = vec![ty];
    while let Some(node) = pending.pop() {
        if node == needle {
            return true;
        }
        match node {
            ResolvedTy::Generator {
                yields,
                returns,
                producers,
            } => {
                pending.push(yields);
                pending.push(returns);
                for producer in producers {
                    pending.extend(producer.arguments.iter().map(|(_, ty)| ty));
                }
            }
            ResolvedTy::GenericCallable { callable, .. } => {
                if let ResolvedTy::Closure { captures, .. } = callable.callable_body() {
                    pending.extend(captures.iter());
                }
            }
            ResolvedTy::Tuple(elements) => pending.extend(elements.iter()),
            ResolvedTy::Array(element, _) | ResolvedTy::Slice(element) => pending.push(element),
            ResolvedTy::Named { args, .. } => pending.extend(args.iter()),
            ResolvedTy::Function { params, ret, .. } => {
                pending.extend(params.iter().map(|parameter| &parameter.ty));
                pending.push(ret);
            }
            ResolvedTy::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                pending.extend(params.iter().map(|parameter| &parameter.ty));
                pending.push(ret);
                pending.extend(captures.iter());
            }
            ResolvedTy::Pointer { pointee, .. } | ResolvedTy::Borrow { pointee } => {
                pending.push(pointee);
            }
            ResolvedTy::Task(inner) => pending.push(inner),
            ResolvedTy::TraitObject { traits } => {
                for bound in traits {
                    pending.extend(bound.args.iter());
                    pending.extend(bound.assoc_bindings.iter().map(|(_, ty)| ty));
                }
            }
            _ => {}
        }
    }
    false
}
