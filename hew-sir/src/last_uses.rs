//! Find the arguments that a body is finished with once a call returns.
//!
//! This only weighs costs. An argument taken for finished that is needed after
//! all is copied at the call.

use crate::{
    BlockId, OwnKind, PlaceBase, PlaceId, PlaceOrigin, SemBlock, SemFunction, SemOp, SemOpKind,
    SemTerminator, ValueId,
};
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Owner {
    Place(PlaceId),
    Value(ValueId),
}

/// The contents that a value or place refers to: some fields below an owner.
#[derive(Clone)]
pub(crate) struct Contents {
    pub(crate) owner: Owner,
    path: Vec<u32>,
    /// Set below an enum payload, whose fields are not told apart.
    payload: bool,
}

impl Contents {
    fn of(owner: Owner) -> Self {
        Self {
            owner,
            path: Vec::new(),
            payload: false,
        }
    }

    fn field(mut self, field: u32) -> Self {
        if !self.payload {
            self.path.push(field);
        }
        self
    }

    /// Whether `self` is `other` or contains it.
    fn contains(&self, other: &Self) -> bool {
        self.owner == other.owner
            && other.path.starts_with(&self.path)
            && (!self.payload || other.payload && self.path == other.path)
    }

    fn overlaps(&self, other: &Self) -> bool {
        self.owner == other.owner
            && (self.path.starts_with(&other.path) || other.path.starts_with(&self.path))
    }
}

pub(crate) struct LastUses<'a> {
    function: &'a SemFunction,
    blocks: HashMap<BlockId, &'a SemBlock>,
    borrows: HashMap<ValueId, &'a SemOpKind>,
    owned: HashSet<ValueId>,
}

impl<'a> LastUses<'a> {
    pub(crate) fn new(function: &'a SemFunction) -> Self {
        let mut borrows = HashMap::default();
        let mut owned = HashSet::default();
        let mut define = |value, own| {
            if own == OwnKind::Owned {
                owned.insert(value);
            }
        };
        let args = function.blocks.iter().flat_map(|block| &block.args);
        for arg in function.params.iter().chain(args) {
            define(arg.value, arg.own);
        }
        for block in &function.blocks {
            for op in block.operations() {
                for result in &op.results {
                    define(result.id, result.own);
                    if is_borrow(&op.kind) {
                        borrows.insert(result.id, &op.kind);
                    }
                }
            }
            block
                .terminator
                .visit_results(|result| define(result.id, result.own));
        }
        Self {
            function,
            blocks: function.blocks.iter().map(|b| (b.id, b)).collect(),
            borrows,
            owned,
        }
    }

    pub(crate) fn contents(&self, value: ValueId) -> Contents {
        match self.borrows.get(&value) {
            Some(SemOpKind::LoadBorrow { place }) => self.place(*place),
            Some(SemOpKind::BeginBorrow { owner }) => self.contents(owner.value),
            Some(SemOpKind::AggregateProjectBorrow {
                aggregate, field, ..
            }) => self.contents(aggregate.value).field(*field),
            Some(SemOpKind::VariantProjectBorrow { source, .. }) => Contents {
                payload: true,
                ..self.contents(source.value)
            },
            _ => Contents::of(Owner::Value(value)),
        }
    }

    fn place(&self, place: PlaceId) -> Contents {
        match self.function.places[place.0 as usize].origin {
            PlaceOrigin::Aggregate { base, field, .. } => match base {
                PlaceBase::Value(value) => self.contents(value),
                PlaceBase::Place(parent) => self.place(parent),
            }
            .field(field),
            _ => Contents::of(Owner::Place(place)),
        }
    }

    /// Whether the body can give `owner` away. State, captures and loans
    /// belong to someone else.
    pub(crate) fn owns(&self, owner: Owner) -> bool {
        match owner {
            Owner::Place(place) => {
                self.function.places[place.0 as usize].origin == PlaceOrigin::Local
            }
            Owner::Value(value) => self.owned.contains(&value),
        }
    }

    fn reads(&self, op: &SemOp, contents: &Contents) -> bool {
        let mut read = false;
        match &op.kind {
            SemOpKind::DestroyValue { .. } | SemOpKind::EndBorrow { .. } => {}
            // What reads through the borrow counts, not the borrow itself.
            kind if is_borrow(kind) => {}
            SemOpKind::AggregateProjectCopy {
                aggregate, field, ..
            } => {
                read = self
                    .contents(aggregate.value)
                    .field(*field)
                    .overlaps(contents);
            }
            kind => {
                kind.visit_places(|place| read |= self.place(place).overlaps(contents));
                kind.visit_operands(|_, operand| {
                    read |= self.contents(operand.value).overlaps(contents);
                });
            }
        }
        read
    }

    /// Whether `op` replaces or ends `contents`, so later reads see others.
    fn replaces(&self, op: &SemOp, contents: &Contents) -> bool {
        match op.kind {
            SemOpKind::AllocPlace { place }
            | SemOpKind::StoreInit { place, .. }
            | SemOpKind::StoreAssign { place, .. }
            | SemOpKind::EndLifetime { place } => self.place(place).contains(contents),
            _ => op
                .results
                .iter()
                .any(|result| contents.owner == Owner::Value(result.id)),
        }
    }

    /// Whether nothing reads `contents` after operation `index` of `block`.
    /// The terminator counts as the operation after the last one.
    pub(crate) fn finished(&self, contents: &Contents, block: &'a SemBlock, index: usize) -> bool {
        let deferred = self
            .function
            .blocks
            .iter()
            .flat_map(SemBlock::operations)
            .any(|op| {
                matches!(op.kind, SemOpKind::RegisterDefer { .. }) && self.reads(op, contents)
            });
        if deferred {
            return false;
        }
        let mut seen = HashSet::default();
        let mut pending = vec![(block, index)];
        while let Some((block, start)) = pending.pop() {
            let mut replaced = false;
            for op in block.operations().skip(start) {
                replaced = self.replaces(op, contents);
                if replaced {
                    break;
                }
                if self.reads(op, contents) {
                    return false;
                }
            }
            if replaced {
                continue;
            }
            if start <= block.ops.len() && self.ends_with_read(&block.terminator, contents) {
                return false;
            }
            let mut defined = false;
            block
                .terminator
                .visit_results(|result| defined |= contents.owner == Owner::Value(result.id));
            if defined {
                continue;
            }
            block.terminator.visit_successors(|edge| {
                let next = self.blocks[&edge.target];
                let defined = next
                    .args
                    .iter()
                    .any(|arg| contents.owner == Owner::Value(arg.value));
                if !defined && seen.insert(edge.target) {
                    pending.push((next, 0));
                }
            });
        }
        true
    }

    fn ends_with_read(&self, terminator: &SemTerminator, contents: &Contents) -> bool {
        let mut read = false;
        if terminator.materialization().is_some() {
            // Already seen as an operation, which knows the field it reads.
            return false;
        }
        terminator.visit_operands(|_, operand| {
            read |= self.contents(operand.value).overlaps(contents);
        });
        read
    }
}

fn is_borrow(kind: &SemOpKind) -> bool {
    matches!(
        kind,
        SemOpKind::LoadBorrow { .. }
            | SemOpKind::BeginBorrow { .. }
            | SemOpKind::AggregateProjectBorrow { .. }
            | SemOpKind::VariantProjectBorrow { .. }
    )
}
