//! Shared recursion bookkeeping for concrete value capabilities.

use crate::type_facts::ValueCapability;
use crate::ResolvedTy;
use rustc_hash::FxHashMap as HashMap;

type Key = (ResolvedTy, ValueCapability);

pub(crate) struct CapabilityWalk<R> {
    states: HashMap<Key, State<R>>,
    active: Vec<(Key, Vec<usize>)>,
    completed: Vec<Key>,
    /// A path outgrew its limit, so what is left of the graph may have no end.
    endless: bool,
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
            endless: false,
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

    fn grows(
        &mut self,
        ty: &ResolvedTy,
        arg_depths: &[usize],
        capability: ValueCapability,
    ) -> bool {
        let ResolvedTy::Named { head, args, .. } = ty else {
            return false;
        };
        if args.is_empty() {
            return false;
        }
        let around = self
            .active
            .iter()
            .filter(|((previous, operation), _)| {
                *operation == capability
                    && matches!(previous, ResolvedTy::Named { head: previous, .. } if previous == head)
            })
            .map(|((previous, _), _)| type_size(previous));
        self.endless = self.endless || outgrows(type_size(ty), around);
        self.endless
            || self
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

/// The types directly inside `ty` that an instance of it can store.
fn for_each_part<'a>(ty: &'a ResolvedTy, visit: &mut impl FnMut(&'a ResolvedTy)) {
    match ty {
        ResolvedTy::Generator {
            yields,
            returns,
            producers,
        } => {
            visit(yields);
            visit(returns);
            for producer in producers {
                producer.arguments.iter().for_each(|(_, ty)| visit(ty));
            }
        }
        ResolvedTy::GenericCallable { callable, .. } => {
            if let ResolvedTy::Closure { captures, .. } = callable.callable_body() {
                captures.iter().for_each(visit);
            }
        }
        ResolvedTy::Tuple(elements) => elements.iter().for_each(visit),
        ResolvedTy::Array(inner, _)
        | ResolvedTy::Slice(inner)
        | ResolvedTy::Pointer { pointee: inner, .. }
        | ResolvedTy::Borrow { pointee: inner }
        | ResolvedTy::Task(inner) => visit(inner),
        ResolvedTy::Named { args, .. } => args.iter().for_each(visit),
        ResolvedTy::Function { params, ret, .. } => {
            for parameter in params {
                visit(&parameter.ty);
            }
            visit(ret);
        }
        ResolvedTy::Closure {
            params,
            ret,
            captures,
            ..
        } => {
            for parameter in params {
                visit(&parameter.ty);
            }
            visit(ret);
            captures.iter().for_each(visit);
        }
        ResolvedTy::TraitObject { traits } => {
            for bound in traits {
                bound.args.iter().for_each(&mut *visit);
                bound.assoc_bindings.iter().for_each(|(_, ty)| visit(ty));
            }
        }
        _ => {}
    }
}

fn type_depth(ty: &ResolvedTy) -> usize {
    let mut max_depth = 0usize;
    let mut stack = vec![(ty, 0usize)];
    while let Some((node, depth)) = stack.pop() {
        max_depth = max_depth.max(depth);
        for_each_part(node, &mut |part| stack.push((part, depth + 1)));
    }
    max_depth
}

/// How many types `ty` is made of.
pub(crate) fn type_size(ty: &ResolvedTy) -> usize {
    let mut size = 0;
    let mut pending = vec![ty];
    while let Some(node) = pending.pop() {
        size += 1;
        for_each_part(node, &mut |part| pending.push(part));
    }
    size
}

/// Ever larger instances of one declaration a member walk follows on one path.
const MAX_GROWING_INSTANCES: usize = 32;
/// The largest instance a walk enters below a smaller one of its declaration.
const MAX_RECURSIVE_INSTANCE_SIZE: usize = 4096;

/// Whether a member walk gives up on an instance of size `size`, given the
/// sizes of the same declaration's instances around it.
///
/// An associated type can compute the next instance from the last one, and
/// need not contain it: `Vec<T>` can lead to `Vec<(T, T)>`. Whether that ends
/// can't be read off the declarations, so every walk stops here instead.
pub(crate) fn outgrows(size: usize, around: impl Iterator<Item = usize>) -> bool {
    let smaller = around.filter(|previous| *previous < size).count();
    smaller >= MAX_GROWING_INSTANCES || (smaller > 0 && size > MAX_RECURSIVE_INSTANCE_SIZE)
}

fn contains_type(ty: &ResolvedTy, needle: &ResolvedTy) -> bool {
    let mut pending = vec![ty];
    while let Some(node) = pending.pop() {
        if node == needle {
            return true;
        }
        for_each_part(node, &mut |part| pending.push(part));
    }
    false
}
