//! Receiver identity accompanying the existing lifetime flow.
//!
//! This is provenance, not a second availability analysis. Availability still
//! decides whether a value or field is live. The origins distinguish an
//! incoming terminal receiver, held by the method's own bindings, from other
//! linear owners; a receiver stored in another value becomes one of those. An
//! authored opaque close also tracks its receiver through local wrappers
//! so implicit cleanup cannot pass it back to the same close.

use std::collections::{BTreeMap, BTreeSet};

use crate::{
    AggregateShapeId, AggregateShapeRef, OwnerRoot, PlacePlan, SemFunction, SemOp, SemOpKind,
    ValueId,
};

const RECEIVER: u8 = 1;
const OTHER: u8 = 2;
type Tree = BTreeMap<Vec<u32>, u8>;

/// How a released owner holds a consuming method's receiver.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ReceiverHeld {
    No,
    /// The owner holds only other linear values.
    Other,
    /// The owner is the receiver itself, in whichever local it was moved to.
    Whole,
    /// The owner holds the receiver on some paths and another linear value
    /// on others.
    Ambiguous,
}

#[derive(Clone, Default)]
pub(super) struct Origins {
    contents: BTreeMap<OwnerRoot, Tree>,
    tracks_opaque_receiver: bool,
}

/// The origins under `path`. Only the receiver's own root is the receiver:
/// a field of it, destructured or projected, is an ordinary value, unless an
/// opaque close follows its receiver through every wrapper.
fn select(tree: &Tree, path: &[u32], follows_receiver: bool) -> Tree {
    let mut selected = Tree::new();
    for (key, &origin) in tree {
        let (tail, origin) = if let Some(tail) = key.strip_prefix(path) {
            (tail.to_vec(), origin)
        } else if path.starts_with(key) {
            // An opaque incoming aggregate's origin applies to its children.
            // A join with a more precise sibling path cannot erase that fact.
            let origin = if follows_receiver || origin & RECEIVER == 0 {
                origin
            } else {
                origin & !RECEIVER | OTHER
            };
            (Vec::new(), origin)
        } else {
            continue;
        };
        *selected.entry(tail).or_default() |= origin;
    }
    selected
}

fn nest(target: &mut Tree, field: u32, tree: Tree) {
    for (mut path, origin) in tree {
        path.insert(0, field);
        target.insert(path, origin);
    }
}

impl Origins {
    pub(super) fn parameters(
        function: &SemFunction,
        linear: &BTreeSet<ValueId>,
        opaque_receiver: Option<ValueId>,
    ) -> Self {
        Self {
            contents: function
                .params
                .iter()
                .filter(|param| {
                    linear.contains(&param.value) || opaque_receiver == Some(param.value)
                })
                .map(|param| {
                    let origin = if function.terminal_receiver == Some(param.value)
                        || opaque_receiver == Some(param.value)
                    {
                        RECEIVER
                    } else {
                        OTHER
                    };
                    (
                        OwnerRoot::Value(param.value),
                        BTreeMap::from([(Vec::new(), origin)]),
                    )
                })
                .collect(),
            tracks_opaque_receiver: opaque_receiver.is_some(),
        }
    }

    pub(super) fn join(&mut self, other: &Self) -> bool {
        let mut changed = false;
        for (root, tree) in other.contents.iter().filter(|(_, tree)| !tree.is_empty()) {
            let target = self.contents.entry(*root).or_default();
            for (path, origin) in tree {
                let entry = target.entry(path.clone()).or_default();
                changed |= *entry | origin != *entry;
                *entry |= origin;
            }
        }
        changed
    }

    pub(super) fn remove_value(&mut self, value: ValueId) {
        self.contents.remove(&OwnerRoot::Value(value));
    }

    pub(super) fn define(&mut self, value: ValueId, linear: bool) {
        self.set(
            value,
            if linear {
                BTreeMap::from([(Vec::new(), OTHER)])
            } else {
                Tree::new()
            },
        );
    }

    fn value(&self, value: ValueId) -> Tree {
        self.contents
            .get(&OwnerRoot::Value(value))
            .cloned()
            .unwrap_or_default()
    }

    fn set(&mut self, value: ValueId, tree: Tree) {
        if tree.is_empty() {
            self.remove_value(value);
        } else {
            self.contents.insert(OwnerRoot::Value(value), tree);
        }
    }

    pub(super) fn transfer_value(&mut self, before: &Self, source: ValueId, destination: ValueId) {
        self.set(destination, before.value(source));
    }

    fn path(plan: &PlacePlan, place: crate::PlaceId) -> (OwnerRoot, Vec<u32>) {
        // An unpartitioned local is its own root.
        plan.projection(place).map_or_else(
            || (OwnerRoot::Local(place), Vec::new()),
            |projection| {
                (
                    projection.root,
                    projection.path.iter().map(|step| step.field).collect(),
                )
            },
        )
    }

    fn place(&self, plan: &PlacePlan, place: crate::PlaceId) -> Tree {
        let (root, path) = Self::path(plan, place);
        self.contents
            .get(&root)
            .map(|tree| select(tree, &path, self.tracks_opaque_receiver))
            .unwrap_or_default()
    }

    fn replace_place(
        &mut self,
        plan: &PlacePlan,
        place: crate::PlaceId,
        replacement: Tree,
        linear_places: &BTreeSet<crate::PlaceId>,
    ) {
        let (root, prefix) = Self::path(plan, place);
        // Refine an opaque boundary origin using the already-checked content
        // partition before removing one field. Otherwise its ancestor taint
        // would survive even after its last linear child was consumed.
        if let Some(leaves) = plan.leaves(root) {
            let before = self.contents.get(&root).cloned().unwrap_or_default();
            let mut refined = Tree::new();
            for leaf in leaves
                .iter()
                .filter(|leaf| self.tracks_opaque_receiver || linear_places.contains(leaf))
            {
                let (_, path) = Self::path(plan, *leaf);
                for (tail, origin) in select(&before, &path, self.tracks_opaque_receiver) {
                    let mut full = path.clone();
                    full.extend(tail);
                    *refined.entry(full).or_default() |= origin;
                }
            }
            self.contents.insert(root, refined);
        }
        let tree = self.contents.entry(root).or_default();
        tree.retain(|path, _| !path.starts_with(&prefix));
        for (tail, origin) in replacement {
            let mut path = prefix.clone();
            path.extend(tail);
            tree.insert(path, origin);
        }
        // An absent root has no origins; keeping emptied ones would make
        // every later copy of the state pay for each place ever written.
        if tree.is_empty() {
            self.contents.remove(&root);
        }
    }

    pub(super) fn finishes_receiver(&self, kind: &SemOpKind, plan: &PlacePlan) -> bool {
        let tree = match kind {
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => {
                self.value(value.value)
            }
            SemOpKind::EndLifetime { place } => self.place(plan, *place),
            // Assignment is replacement, never a terminal method exit.
            _ => return false,
        };
        !tree.is_empty() && tree.values().all(|origin| *origin == RECEIVER)
    }

    /// Whether an owner holds the terminal receiver itself, may hold it or
    /// another linear value, or holds no receiver.
    pub(super) fn receiver_held(&self, plan: &PlacePlan, base: crate::PlaceBase) -> ReceiverHeld {
        let tree = match base {
            crate::PlaceBase::Value(value) => self.value(value),
            crate::PlaceBase::Place(place) => self.place(plan, place),
        };
        if tree.is_empty() {
            ReceiverHeld::No
        } else if !tree.values().any(|origin| origin & RECEIVER != 0) {
            ReceiverHeld::Other
        } else if tree.len() == 1 && tree.get(&Vec::new()) == Some(&RECEIVER) {
            ReceiverHeld::Whole
        } else {
            ReceiverHeld::Ambiguous
        }
    }

    /// Whether a value holds the terminal receiver, whole or inside another
    /// value built from it.
    pub(super) fn holds_receiver(&self, value: ValueId) -> bool {
        self.value(value)
            .values()
            .any(|origin| origin & RECEIVER != 0)
    }

    pub(super) fn drops_opaque_receiver(&self, kind: &SemOpKind, plan: &PlacePlan) -> bool {
        if !self.tracks_opaque_receiver {
            return false;
        }
        let tree = match kind {
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => {
                self.value(value.value)
            }
            SemOpKind::EndLifetime { place } | SemOpKind::StoreAssign { place, .. } => {
                self.place(plan, *place)
            }
            _ => return false,
        };
        tree.values().any(|origin| origin & RECEIVER != 0)
    }

    /// A terminal receiver stored in another value is an ordinary linear
    /// value from then on. An opaque close keeps following its receiver.
    fn store(&self, tree: &mut Tree) {
        if self.tracks_opaque_receiver {
            return;
        }
        for origin in tree.values_mut() {
            if *origin & RECEIVER != 0 {
                *origin = *origin & !RECEIVER | OTHER;
            }
        }
    }

    /// Erased ownership releases through a descriptor. In particular, a loop
    /// that wraps a closure in another closure must converge without growing
    /// a new projection path on each iteration.
    fn transfer_erased(
        &mut self,
        before: &Self,
        result: Option<ValueId>,
        inputs: &[crate::Operand],
    ) {
        if let Some(result) = result.filter(|_| {
            inputs.iter().any(|input| {
                before
                    .contents
                    .get(&OwnerRoot::Value(input.value))
                    .is_some_and(|tree| tree.values().any(|origin| origin & RECEIVER != 0))
            })
        }) {
            // An opaque close follows the erased owner as the receiver itself.
            self.set(result, BTreeMap::from([(Vec::new(), RECEIVER)]));
        }
    }

    pub(super) fn operation(
        &mut self,
        before: &Self,
        op: &SemOp,
        plan: &PlacePlan,
        marked: &BTreeSet<AggregateShapeId>,
        linear: &BTreeSet<ValueId>,
        linear_places: &BTreeSet<crate::PlaceId>,
    ) {
        let result = op.results.first().map(|result| result.id);
        match &op.kind {
            SemOpKind::Move { source }
            | SemOpKind::CallableCoerce { source, .. }
            | SemOpKind::GeneratorCoerce { source } => {
                if let Some(result) = result.filter(|_| {
                    self.tracks_opaque_receiver || matches!(op.kind, SemOpKind::Move { .. })
                }) {
                    self.transfer_value(before, source.value, result);
                }
            }
            SemOpKind::GeneratorMake { callable, .. }
            | SemOpKind::DynMake {
                value: callable, ..
            } if self.tracks_opaque_receiver => {
                self.transfer_erased(before, result, std::slice::from_ref(callable));
            }
            SemOpKind::ClosureMake { fields, .. } if self.tracks_opaque_receiver => {
                self.transfer_erased(before, result, fields);
            }
            SemOpKind::TupleMake { elements }
            | SemOpKind::AggregateMake {
                fields: elements, ..
            }
            | SemOpKind::ArrayMake { fields: elements }
            | SemOpKind::VariantMake {
                fields: elements, ..
            } => {
                let Some(result) = result else {
                    return;
                };
                let mut tree = Tree::new();
                for (index, operand) in elements.iter().enumerate() {
                    let mut element = before.value(operand.value);
                    self.store(&mut element);
                    nest(
                        &mut tree,
                        u32::try_from(index).expect("verified field count"),
                        element,
                    );
                }
                let nominal = matches!(op.kind, SemOpKind::AggregateMake { shape: AggregateShapeRef::Record(shape), .. } if marked.contains(&shape));
                if linear.contains(&result) && (nominal || tree.is_empty()) {
                    tree.insert(Vec::new(), OTHER);
                }
                self.set(result, tree);
            }
            SemOpKind::Destructure { aggregate, .. }
            | SemOpKind::VariantDestructure {
                source: aggregate, ..
            } => {
                let tree = before.value(aggregate.value);
                for (field, result) in op.results.iter().enumerate() {
                    let selected = select(
                        &tree,
                        &[u32::try_from(field).expect("verified field count")],
                        self.tracks_opaque_receiver,
                    );
                    // An unexpanded incoming aggregate remains an unrelated owner.
                    if !(linear.contains(&result.id)
                        || self.tracks_opaque_receiver && result.own == crate::OwnKind::Owned)
                    {
                        self.set(result.id, Tree::new());
                    } else if !selected.is_empty() {
                        self.set(result.id, selected);
                    }
                }
            }
            SemOpKind::LoadTake { place } => {
                if let Some(result) = result {
                    let selected = before.place(plan, *place);
                    if !linear.contains(&result) && !self.tracks_opaque_receiver {
                        self.set(result, Tree::new());
                    } else if !selected.is_empty() {
                        self.set(result, selected);
                    }
                }
                self.replace_place(plan, *place, Tree::new(), linear_places);
            }
            SemOpKind::StoreInit { place, value } | SemOpKind::StoreAssign { place, value } => {
                let mut stored = before.value(value.value);
                // A field of another value stores the receiver; a local of
                // its own still holds it.
                if !Self::path(plan, *place).1.is_empty() {
                    self.store(&mut stored);
                }
                self.replace_place(plan, *place, stored, linear_places);
            }
            SemOpKind::EndLifetime { place } => {
                self.replace_place(plan, *place, Tree::new(), linear_places);
            }
            _ => {}
        }
    }
}
