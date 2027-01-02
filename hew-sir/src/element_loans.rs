//! Lend an indexed element instead of copying it when the body only reads it.
//!
//! Lowering reads `rows[i]` as an independent copy, which is right wherever
//! the element is kept. Most reads only look inside it, so the copy is made
//! and released around a use that a loan would serve. This pass proposes the
//! loan: the call borrows the element, every read of the copy reads the loan,
//! and the collection stays borrowed until the last of them. An element with
//! no name, as in `rows[i].n = rows[i].n + 1`, is lent only as far as its last
//! read, so the statement may go on to change the collection.
//!
//! The ownership verifier decides. A proposal it refuses, such as one that
//! would keep a collection borrowed while the body changes it, is dropped and
//! that read stays a copy. So is a loan that costs more than the copy: one held
//! where the collection would otherwise move, and one that would keep a
//! temporary collection in memory after the expression that reads it.

use std::collections::{BTreeMap, BTreeSet};

use hew_types::runtime_call::{ArrayValueOp, MapValueOp};
use hew_types::{ResolvedTy, RuntimeCallFamily, RuntimeResultEffect, VecValueOp};

use crate::ownership::TypeFactTable;
use crate::verify::BodyChecks;
use crate::{
    AggregateShapeRef, BindingTarget, BlockId, BoundaryDecision, CallResult, CallableId, OpId,
    Operand, OwnKind, PlaceId, PlaceOrigin, SemAggregateShape, SemBlock, SemFunction, SemOp,
    SemOpKind, SemTerminator, SemVariantShape, ValueDef, ValueId,
};

/// Lend every indexed element whose copy this body only reads.
pub(crate) fn lend_elements(
    checks: &BodyChecks<'_>,
    function: &mut SemFunction,
) -> Option<crate::CheckedFunction> {
    Pass {
        checks,
        silent: checks.silent_types(),
        flow: Flow::new(function),
    }
    .lend(function)
}

/// How many versions of one body are verified. Two or three settle almost any
/// body, and one that needs more than this keeps the copies that are left.
pub(crate) const MAX_ATTEMPTS: usize = 16;

/// Blocks that write, release or move a local while a loan holds it.
type Conflicts = BTreeSet<(BlockId, PlaceId)>;

/// Where one proposed loan is live, and the locals it borrows from.
struct Loan {
    site: BlockId,
    locals: BTreeSet<PlaceId>,
    covered: BTreeSet<BlockId>,
}

impl Loan {
    fn conflicts_with(&self, conflicts: &Conflicts) -> bool {
        conflicts
            .iter()
            .any(|(block, local)| self.covered.contains(block) && self.locals.contains(local))
    }
}

struct Pass<'a> {
    checks: &'a BodyChecks<'a>,
    silent: SilentTypes<'a>,
    flow: Flow,
}

/// The control flow of a body. A loan changes no edge.
struct Flow {
    /// The source of every edge into each block, by the block's index.
    edges: Vec<Vec<BlockId>>,
    /// Blocks from which the body can still return.
    returns: BTreeSet<BlockId>,
}

impl Flow {
    fn new(function: &SemFunction) -> Self {
        let mut edges = vec![Vec::new(); function.blocks.len()];
        let mut pending = Vec::new();
        for block in &function.blocks {
            block
                .terminator
                .visit_successors(|edge| edges[edge.target.0 as usize].push(block.id));
            if matches!(block.terminator, SemTerminator::Return { .. }) {
                pending.push(block.id);
            }
        }
        let mut returns = BTreeSet::new();
        while let Some(id) = pending.pop() {
            if returns.insert(id) {
                pending.extend(&edges[id.0 as usize]);
            }
        }
        Self { edges, returns }
    }

    fn into(&self, block: BlockId) -> &[BlockId] {
        &self.edges[block.0 as usize]
    }
}

impl Pass<'_> {
    fn lend(&mut self, function: &mut SemFunction) -> Option<crate::CheckedFunction> {
        let sites: Vec<BlockId> = function
            .blocks
            .iter()
            .filter(|block| self.copies_silent_element(&block.terminator))
            .map(|block| block.id)
            .collect();
        if sites.is_empty() {
            return None;
        }
        let moved = crate::optimize::dead_local_reads(
            self.checks.defs,
            function,
            (self.checks.aggregates, self.checks.variants),
            self.checks.facts,
        );
        let mut attempts = MAX_ATTEMPTS;
        self.lend_sites(function, &sites, &moved, &mut attempts)
    }

    /// Lend every site that can be lent. The checks name the loans that stand in
    /// the way of a write or a move, and halving finds any others.
    fn lend_sites(
        &mut self,
        function: &mut SemFunction,
        sites: &[BlockId],
        moved: &[OpId],
        attempts: &mut usize,
    ) -> Option<crate::CheckedFunction> {
        let mut sites = sites.to_vec();
        while *attempts > 0 {
            *attempts -= 1;
            let mut proposed = function.clone();
            let mut next = next_identities(function);
            let loans: Vec<_> = sites
                .iter()
                .filter_map(|&site| self.propose(&mut proposed, site, &mut next))
                .collect();
            if loans.is_empty() {
                return None;
            }
            let conflicts = match self.check_loans(&proposed, moved) {
                Ok(checked) => {
                    *function = proposed;
                    return Some(checked);
                }
                Err(conflicts) => conflicts,
            };
            let kept: Vec<_> = loans
                .iter()
                .filter(|loan| !loan.conflicts_with(&conflicts))
                .map(|loan| loan.site)
                .collect();
            if kept.len() == loans.len() {
                if kept.len() > 1 {
                    let (first, second) = kept.split_at(kept.len() / 2);
                    let changed = self.lend_sites(function, first, moved, attempts);
                    return self
                        .lend_sites(function, second, moved, attempts)
                        .or(changed);
                }
                return None;
            }
            sites = kept;
        }
        None
    }

    /// Return the checked body or each block that needs a local back
    /// while something borrows it.
    ///
    /// A local that moved out at its last use must still do so. A loan held
    /// there would make that use share the whole collection.
    fn check_loans(
        &self,
        function: &SemFunction,
        moved: &[OpId],
    ) -> Result<crate::CheckedFunction, Conflicts> {
        let checked = self.checks.check(function).map_err(|refused| {
            refused
                .into_iter()
                .filter_map(|diagnostic| match diagnostic.kind {
                    crate::SirDiagnosticKind::PlaceLifetime { block, place, .. } => {
                        Some((block, root_local(function, place)?))
                    }
                    _ => None,
                })
                .collect::<Conflicts>()
        })?;
        if moved.is_empty() {
            return Ok(checked);
        }
        let still = crate::optimize::dead_local_reads(
            self.checks.defs,
            function,
            (self.checks.aggregates, self.checks.variants),
            self.checks.facts,
        );
        let mut lost = Conflicts::new();
        for block in &function.blocks {
            for op in block.operations() {
                if let SemOpKind::LoadCopy { place } = op.kind {
                    if moved.binary_search(&op.id).is_ok() && still.binary_search(&op.id).is_err() {
                        lost.insert((block.id, place));
                    }
                }
            }
        }
        if lost.is_empty() {
            Ok(checked)
        } else {
            Err(lost)
        }
    }

    /// `next` holds the first value and operation identities not in use.
    fn propose(
        &mut self,
        function: &mut SemFunction,
        site: BlockId,
        next: &mut (u32, u32),
    ) -> Option<Loan> {
        let proposal = Proposal::new(function, &self.flow, site, *next)?;
        // Releasing a temporary collection later must not be observable.
        if !proposal
            .delayed_releases
            .iter()
            .all(|ty| self.silent.contains(ty))
        {
            return None;
        }
        let loan = Loan {
            site,
            locals: proposal.locals.clone(),
            covered: proposal.covered.clone(),
        };
        *next = proposal.apply(function, self.checks.facts);
        Some(loan)
    }

    fn copies_silent_element(&mut self, terminator: &SemTerminator) -> bool {
        copied_element(terminator).is_some_and(|element| self.silent.contains(&element.ty))
    }
}

/// The owned copy that an indexed read makes of an element.
pub(crate) fn copied_element(terminator: &SemTerminator) -> Option<&ValueDef> {
    match terminator {
        SemTerminator::RtCall {
            family,
            result: CallResult::Value(result),
            ..
        } if lending_family(*family).is_some() && result.own == OwnKind::Owned => Some(result),
        _ => None,
    }
}

/// Which types a program cannot observe being copied or released.
pub(crate) struct SilentTypes<'a> {
    facts: &'a TypeFactTable,
    aggregates: &'a [SemAggregateShape],
    variants: &'a [SemVariantShape],
    clone_impls: &'a BTreeMap<ResolvedTy, CallableId>,
    known: BTreeMap<ResolvedTy, bool>,
}

impl<'a> SilentTypes<'a> {
    pub(crate) fn new(
        facts: &'a TypeFactTable,
        aggregates: &'a [SemAggregateShape],
        variants: &'a [SemVariantShape],
        clone_impls: &'a BTreeMap<ResolvedTy, CallableId>,
    ) -> Self {
        Self {
            facts,
            aggregates,
            variants,
            clone_impls,
            known: BTreeMap::new(),
        }
    }

    /// Whether a program cannot tell how many owners a value has or when one
    /// is released, and how many times an authored `Clone` runs: it reaches
    /// no shared handle, resource or authored copy. Lowering lends an element
    /// with an authored `Clone` where the source reads it in place.
    pub(crate) fn contains(&mut self, ty: &ResolvedTy) -> bool {
        if let Some(&known) = self.known.get(ty) {
            return known;
        }
        // A recursive type is silent when everything else it reaches is.
        self.known.insert(ty.clone(), true);
        let silent = !self.clone_impls.contains_key(ty)
            && !crate::is_actor_reference(ty)
            && self
                .facts
                .get(ty)
                .is_some_and(|row| crate::ownership::holders_are_silent(row.class))
            && crate::derived_capability_components(ty, self.aggregates, self.variants)
                .is_ok_and(|parts| parts.iter().all(|part| self.contains(part)));
        if !silent {
            // Answers found while this one was assumed may rest on it.
            self.known.retain(|_, answer| !*answer);
        }
        self.known.insert(ty.clone(), silent);
        silent
    }
}

/// The lending form of a copying element read.
fn lending_family(family: RuntimeCallFamily) -> Option<RuntimeCallFamily> {
    match family {
        RuntimeCallFamily::Vector(VecValueOp::Index) => {
            Some(RuntimeCallFamily::Vector(VecValueOp::IndexBorrow))
        }
        RuntimeCallFamily::Array(ArrayValueOp::Index) => {
            Some(RuntimeCallFamily::Array(ArrayValueOp::IndexBorrow))
        }
        RuntimeCallFamily::Map(MapValueOp::Index) => {
            Some(RuntimeCallFamily::Map(MapValueOp::IndexBorrow))
        }
        _ => None,
    }
}

/// Whether a terminator runs other code, waits, or goes around a loop.
fn runs_for_long(terminator: &SemTerminator) -> bool {
    matches!(
        terminator,
        SemTerminator::Call { .. }
            | SemTerminator::IndirectCall { .. }
            | SemTerminator::DynCall { .. }
            | SemTerminator::ActorCall { .. }
            | SemTerminator::ExternCall { .. }
            | SemTerminator::Safepoint { .. }
            | SemTerminator::Suspend { .. }
    )
}

/// One field selection below a local that will read through a loan.
struct Selection {
    shape: AggregateShapeRef,
    field: u32,
    ty: ResolvedTy,
}

/// A place whose contents are, or are part of, an element to lend.
struct LentPlace {
    owner: ValueId,
    path: Vec<Selection>,
}

/// What the loan holds at one point of a path.
#[derive(Clone, PartialEq, Default)]
struct Held {
    /// Element values, or payloads of one, still to be released.
    open: BTreeSet<ValueId>,
    /// Values a switch took apart, outermost first.
    switched: Vec<ValueId>,
    /// Releases of the collection put off until the loan ends.
    delayed: Vec<SemOp>,
}

impl Held {
    fn delays_release(&self) -> bool {
        self.delayed
            .iter()
            .any(|op| matches!(op.kind, SemOpKind::DestroyValue { .. }))
    }
}

/// Where an element without a name is read for the last time.
#[derive(Default)]
struct LastReads {
    /// The last reading operation of each block that has one.
    ops: BTreeMap<BlockId, usize>,
    /// Blocks whose terminator, or a block after them, still reads it.
    past_end: BTreeSet<BlockId>,
    /// The operations that release it.
    releases: Vec<(BlockId, usize)>,
    /// Parts of it that an operation lends.
    parts: BTreeSet<ValueId>,
}

impl LastReads {
    fn read(&mut self, block: BlockId, index: usize, op: &SemOp) {
        let last = self.ops.entry(block).or_insert(index);
        *last = index.max(*last);
        let results = op.results.iter();
        let lent = results.filter(|result| result.own == OwnKind::Guaranteed);
        self.parts.extend(lent.map(|result| result.id));
    }
}

fn reads_any(op: &SemOp, values: &BTreeSet<ValueId>) -> bool {
    let mut reads = false;
    op.visit_operands(|_, operand| reads |= values.contains(&operand.value));
    reads
}

/// Changes to one block's operations, by their place before any change.
#[derive(Default)]
struct Edit {
    removed: BTreeSet<usize>,
    inserted: BTreeMap<usize, Vec<SemOp>>,
}

impl Edit {
    fn apply(mut self, ops: &mut Vec<SemOp>) {
        let before = std::mem::take(ops);
        let end = before.len();
        ops.reserve(end + 2);
        for (index, op) in before.into_iter().enumerate() {
            ops.extend(self.inserted.remove(&index).into_iter().flatten());
            if !self.removed.contains(&index) {
                ops.push(op);
            }
        }
        ops.extend(self.inserted.remove(&end).into_iter().flatten());
    }
}

/// The rewrite of one element read and everything its copy reaches.
struct Proposal<'a> {
    flow: &'a Flow,
    site: BlockId,
    /// The copy, and each payload a switch takes out of it.
    lent: BTreeSet<ValueId>,
    places: BTreeMap<PlaceId, LentPlace>,
    /// Blocks on a path the loan covers, with their new operations.
    blocks: BTreeMap<BlockId, Vec<SemOp>>,
    /// Changes where the loan ends at the last read instead.
    edits: BTreeMap<BlockId, Edit>,
    /// The reads and releases of the copy and its payloads.
    reads: LastReads,
    /// The blocks where the loan is live.
    covered: BTreeSet<BlockId>,
    delayed_releases: Vec<ResolvedTy>,
    /// Locals the collection is borrowed from.
    locals: BTreeSet<PlaceId>,
    next_value: u32,
    next_op: u32,
}

impl<'a> Proposal<'a> {
    fn new(
        function: &SemFunction,
        flow: &'a Flow,
        site: BlockId,
        (next_value, next_op): (u32, u32),
    ) -> Option<Self> {
        let block = block_named(function, site)?;
        let SemTerminator::RtCall {
            family,
            args,
            result: CallResult::Value(result),
            normal,
            ..
        } = &block.terminator
        else {
            return None;
        };
        lending_family(*family)?;
        let collection = args.first()?.operand.value;
        if normal.args.len() != 1 || normal.args[0].value != result.id {
            return None;
        }
        let [element] = block_named(function, normal.target)?.args.as_slice() else {
            return None;
        };
        if element.own != OwnKind::Owned || flow.into(normal.target).len() != 1 {
            return None;
        }

        let mut proposal = Self {
            flow,
            site,
            lent: BTreeSet::from([element.value]),
            places: BTreeMap::new(),
            blocks: BTreeMap::new(),
            edits: BTreeMap::new(),
            reads: LastReads::default(),
            covered: BTreeSet::new(),
            delayed_releases: Vec::new(),
            locals: BTreeSet::new(),
            next_value,
            next_op,
        };
        let mut pending = vec![element.value];
        let mut looks_inside = false;
        while let Some(value) = pending.pop() {
            looks_inside |= proposal.admit_uses(function, value, &mut pending)?;
        }
        if !looks_inside {
            return None;
        }
        let owners = collection_owners(function, collection);
        proposal.locals = function
            .blocks
            .iter()
            .flat_map(SemBlock::operations)
            .filter_map(|op| match op.kind {
                SemOpKind::LoadBorrow { place } if owners.contains_key(&op.results[0].id) => {
                    root_local(function, place)
                }
                _ => None,
            })
            .collect();
        match proposal.last_reads(function, element.value) {
            Some(reads) => {
                let entry = normal.target;
                // The cleanup of a failure releases what was read one value
                // after the other. Its blocks are shared, unless a path that
                // has ended the loan also runs through them.
                let covered = [true, false].into_iter().any(|share_cleanup| {
                    proposal
                        .cover_reads(
                            function,
                            entry,
                            element.value,
                            &owners,
                            &reads,
                            share_cleanup,
                        )
                        .is_some()
                });
                if !covered {
                    return None;
                }
            }
            None => proposal.cover(function, normal.target, element.value, &owners)?,
        }
        if !proposal.delayed_releases.is_empty() && proposal.outlives_expression(function) {
            return None;
        }
        Some(proposal)
    }

    /// Whether a name or a match arm may hold the element after the expression
    /// that reads it.
    fn outlives_expression(&self, function: &SemFunction) -> bool {
        !self.places.is_empty()
            || self.lent.len() > 1
            || function.bindings.iter().any(|binding| {
                matches!(binding.target, BindingTarget::Value(value)
                    if self.lent.contains(&value))
            })
    }

    /// Admit every use of `value`, or refuse the proposal. Returns whether one
    /// of them does more than copy the whole value.
    fn admit_uses(
        &mut self,
        function: &SemFunction,
        value: ValueId,
        pending: &mut Vec<ValueId>,
    ) -> Option<bool> {
        let mut looks_inside = false;
        for block in &function.blocks {
            // The last of these can be the terminator's own.
            for (index, op) in block.operations().enumerate() {
                let mut uses = 0;
                op.visit_operands(|_, operand| uses += usize::from(operand.value == value));
                if uses == 0 {
                    continue;
                }
                if matches!(op.kind, SemOpKind::DestroyValue { .. }) {
                    self.reads.releases.push((block.id, index));
                } else if index < block.ops.len() {
                    self.reads.read(block.id, index, op);
                }
                match &op.kind {
                    SemOpKind::DestroyValue { .. }
                    | SemOpKind::CopyValue { .. }
                    | SemOpKind::DynClone { .. } => {}
                    SemOpKind::AggregateProjectCopy { .. }
                    | SemOpKind::AggregateProjectBorrow { .. }
                    | SemOpKind::VariantIs { .. }
                    | SemOpKind::VariantProjectCopy { .. }
                    | SemOpKind::VariantProjectBorrow { .. } => looks_inside = true,
                    SemOpKind::StoreInit { place, .. } => {
                        looks_inside |= self.admit_local(function, *place, value)?;
                    }
                    _ => return None,
                }
            }
            let mut uses = 0;
            block
                .terminator
                .visit_operands(|_, operand| uses += usize::from(operand.value == value));
            if uses == 0 {
                continue;
            }
            self.reads.past_end.insert(block.id);
            let mut reads = 0;
            if let Some(op) = block.terminator.materialization() {
                op.visit_operands(|_, operand| reads += usize::from(operand.value == value));
            }
            block.terminator.visit_boundary_operands(|_, operand| {
                if operand.operand.value == value && operand.decision == BoundaryDecision::Borrow {
                    reads += 1;
                    looks_inside = true;
                }
            });
            if let SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } = &block.terminator
            {
                if scrutinee.value == value {
                    reads += 1;
                    looks_inside = true;
                    for arm in arms {
                        if self.flow.into(arm.target.target).len() != 1 {
                            return None;
                        }
                        for payload in &block_named(function, arm.target.target)?.args {
                            if payload.own == OwnKind::Owned && self.lent.insert(payload.value) {
                                pending.push(payload.value);
                            }
                        }
                    }
                }
            }
            if reads != uses {
                return None;
            }
        }
        Some(looks_inside)
    }

    /// Admit a local that only names the element, along with its fields.
    fn admit_local(
        &mut self,
        function: &SemFunction,
        local: PlaceId,
        owner: ValueId,
    ) -> Option<bool> {
        let declared: BTreeMap<_, _> = function
            .places
            .iter()
            .map(|place| (place.id, place))
            .collect();
        let selections = |place: PlaceId| {
            let mut path = Vec::new();
            let mut next = place;
            loop {
                let step = declared.get(&next)?;
                match step.origin {
                    PlaceOrigin::Local => {
                        path.reverse();
                        return (next == local).then_some(path);
                    }
                    PlaceOrigin::Aggregate {
                        base: crate::PlaceBase::Place(base),
                        shape,
                        field,
                    } => {
                        path.push(Selection {
                            shape,
                            field,
                            ty: step.ty.clone(),
                        });
                        next = base;
                    }
                    _ => return None,
                }
            }
        };
        // Only a plain local can turn into a name for the loan.
        if function
            .places
            .iter()
            .any(|place| place.id == local && place.origin != PlaceOrigin::Local)
        {
            return None;
        }
        let places: BTreeMap<_, _> = function
            .places
            .iter()
            .filter_map(|place| {
                selections(place.id).map(|path| (place.id, LentPlace { owner, path }))
            })
            .collect();
        let mut stores = 0;
        let mut looks_inside = false;
        for op in function.blocks.iter().flat_map(SemBlock::operations) {
            let mut named = None;
            op.kind.visit_places(|place| {
                if places.contains_key(&place) {
                    named = Some(place);
                }
            });
            let Some(named) = named else { continue };
            match op.kind {
                SemOpKind::StoreInit { place, .. } if place == local => stores += 1,
                SemOpKind::AllocPlace { .. } | SemOpKind::EndLifetime { .. } if named == local => {}
                SemOpKind::LoadCopy { .. } => looks_inside |= named != local,
                SemOpKind::LoadBorrow { .. } => looks_inside = true,
                _ => return None,
            }
        }
        // A checked copy of a deep field ends the loans on the way down on
        // both of its edges, so neither may be shared.
        let shares_edge = function.blocks.iter().any(|block| match &block.terminator {
            SemTerminator::Materialize {
                operation,
                normal,
                failure,
            } => {
                matches!(operation.kind, SemOpKind::LoadCopy { place }
                    if places.get(&place).is_some_and(|place| place.path.len() > 1))
                    && [normal, failure]
                        .iter()
                        .any(|edge| self.flow.into(edge.target).len() != 1)
            }
            _ => false,
        });
        let names_field = function.bindings.iter().any(|binding| {
            matches!(binding.target, BindingTarget::Place(place)
                if place != local && places.contains_key(&place))
        });
        if stores != 1 || shares_edge || names_field {
            return None;
        }
        self.places.extend(places);
        Some(looks_inside)
    }

    /// Where the element is last read, when no name, match arm or edge holds it
    /// or a part lent from it.
    fn last_reads(&mut self, function: &SemFunction, element: ValueId) -> Option<LastReads> {
        if self.lent.len() > 1 || !self.places.is_empty() {
            return None;
        }
        let mut reads = std::mem::take(&mut self.reads);
        // A part can lend parts of its own.
        let mut known = 0;
        while known != reads.parts.len() {
            known = reads.parts.len();
            for block in &function.blocks {
                for (index, op) in block.ops.iter().enumerate() {
                    if reads_any(op, &reads.parts) {
                        reads.read(block.id, index, op);
                    }
                }
            }
        }
        if !reads.parts.is_empty() {
            for block in &function.blocks {
                block.terminator.visit_operands(|_, operand| {
                    if reads.parts.contains(&operand.value) {
                        reads.past_end.insert(block.id);
                    }
                });
            }
        }
        let lent = |value: ValueId| value == element || reads.parts.contains(&value);
        let named = function
            .bindings
            .iter()
            .any(|binding| matches!(binding.target, BindingTarget::Value(value) if lent(value)));
        if named {
            return None;
        }
        for &id in &reads.past_end {
            let block = block_named(function, id)?;
            let mut passed_on = matches!(
                &block.terminator,
                SemTerminator::RtCall { result: CallResult::Value(result), .. }
                    if result.own == OwnKind::Guaranteed
            );
            block.terminator.visit_successors(|edge| {
                passed_on |= edge.args.iter().any(|arg| lent(arg.value));
            });
            if passed_on {
                return None;
            }
        }
        // A block keeps the loan to its end while a later one still reads.
        let reading = reads.past_end.iter().chain(reads.ops.keys());
        let mut pending: Vec<BlockId> = reading.copied().collect();
        while let Some(id) = pending.pop() {
            if id == self.site {
                continue;
            }
            for &before in self.flow.into(id) {
                if !reads.past_end.contains(&before) {
                    reads.past_end.insert(before);
                    pending.push(before);
                }
            }
        }
        Some(reads)
    }

    /// End the loan on each path after the last read, and drop every release
    /// of the copy. Nothing observes when a silent element is released.
    ///
    /// With `share_cleanup`, a path that can no longer return ends the loan
    /// where it released the copy.
    fn cover_reads(
        &mut self,
        function: &SemFunction,
        entry: BlockId,
        element: ValueId,
        owners: &BTreeMap<ValueId, Option<ResolvedTy>>,
        reads: &LastReads,
        share_cleanup: bool,
    ) -> Option<()> {
        self.covered.clear();
        self.delayed_releases.clear();
        let mut edits: BTreeMap<BlockId, Edit> = BTreeMap::new();
        for &(block, index) in &reads.releases {
            edits.entry(block).or_default().removed.insert(index);
        }
        let mut entered: BTreeMap<BlockId, (Held, usize)> = BTreeMap::new();
        let mut pending = vec![(entry, Held::default())];
        while let Some((id, mut held)) = pending.pop() {
            if let Some((known, edges)) = entered.get_mut(&id) {
                if *known != held {
                    return None;
                }
                *edges += 1;
                continue;
            }
            entered.insert(id, (held.clone(), 1));
            self.covered.insert(id);
            let block = block_named(function, id)?;
            let mut past_end = reads.past_end.contains(&id);
            // The loan lives through this many of the block's operations.
            let mut live = reads.ops.get(&id).map_or(0, |last| last + 1);
            if share_cleanup && live == 0 && !self.flow.returns.contains(&id) {
                let mut releases = reads.releases.iter();
                let release = releases.find(|(block, _)| *block == id);
                past_end |= release.is_none();
                live = release.map_or(0, |(_, index)| *index);
            }
            if past_end {
                live = block.ops.len();
            }
            let edit = edits.entry(id).or_default();
            for (index, op) in block.ops[..live].iter().enumerate() {
                if self.delay_release(&mut held, op, owners) {
                    edit.removed.insert(index);
                }
            }
            if past_end {
                // A temporary collection must not wait for code that runs for long.
                if runs_for_long(&block.terminator) && held.delays_release() {
                    return None;
                }
                let before = pending.len();
                block
                    .terminator
                    .visit_successors(|edge| pending.push((edge.target, held.clone())));
                if pending.len() == before {
                    return None;
                }
            } else {
                let mut ends = vec![self.end_borrow(element)];
                self.end_loan(&mut held, &mut ends);
                edit.inserted.insert(live, ends);
            }
        }
        self.edits = edits;
        // A block also reached without the loan has none to end.
        entered
            .iter()
            .all(|(id, &(_, edges))| edges == self.flow.into(*id).len())
            .then_some(())
    }

    /// Put off an operation that releases the collection the loan reads.
    fn delay_release(
        &mut self,
        held: &mut Held,
        op: &SemOp,
        owners: &BTreeMap<ValueId, Option<ResolvedTy>>,
    ) -> bool {
        let (SemOpKind::EndBorrow { borrow: owner } | SemOpKind::DestroyValue { value: owner }) =
            &op.kind
        else {
            return false;
        };
        let Some(released) = owners.get(&owner.value) else {
            return false;
        };
        if matches!(op.kind, SemOpKind::DestroyValue { .. }) {
            self.delayed_releases.extend(released.clone());
        }
        held.delayed.push(op.clone());
        true
    }

    /// Follow every path from the read to where the copy was released, and
    /// end the loan there. The collection's own release waits for it.
    fn cover(
        &mut self,
        function: &SemFunction,
        entry: BlockId,
        element: ValueId,
        owners: &BTreeMap<ValueId, Option<ResolvedTy>>,
    ) -> Option<()> {
        let mut entered: BTreeMap<BlockId, Held> = BTreeMap::new();
        let mut pending = vec![(
            entry,
            Held {
                open: BTreeSet::from([element]),
                ..Held::default()
            },
        )];
        let mut ended_copies = 0;
        while let Some((id, mut held)) = pending.pop() {
            if let Some(known) = entered.get(&id) {
                if *known != held {
                    return None;
                }
                continue;
            }
            // Coming back to the read would start a second loan inside this one.
            if id == self.site {
                return None;
            }
            entered.insert(id, held.clone());
            self.covered.insert(id);
            let block = block_named(function, id)?;
            let mut ops = Vec::with_capacity(block.ops.len());
            if held.open.is_empty() {
                self.end_loan(&mut held, &mut ops);
                ops.extend(block.ops.iter().cloned());
                self.blocks.insert(id, ops);
                continue;
            }
            let mut rest = block.ops.iter();
            for op in rest.by_ref() {
                let copy = self
                    .released_copy(op)
                    .filter(|value| held.open.contains(value));
                if let Some(value) = copy {
                    ended_copies += 1;
                    held.open.remove(&value);
                    ops.push(self.end_borrow(value));
                    if held.open.is_empty() {
                        self.end_loan(&mut held, &mut ops);
                        break;
                    }
                    continue;
                }
                if self.delay_release(&mut held, op, owners) {
                    continue;
                }
                ops.push(op.clone());
            }
            let ended = held.open.is_empty();
            ops.extend(rest.cloned());
            self.blocks.insert(id, ops);
            if ended {
                continue;
            }
            // A temporary collection must not wait for code that runs for long.
            if runs_for_long(&block.terminator) && held.delays_release() {
                return None;
            }
            match &block.terminator {
                SemTerminator::SwitchVariant {
                    scrutinee, arms, ..
                } if held.open.contains(&scrutinee.value) => {
                    held.open.remove(&scrutinee.value);
                    held.switched.push(scrutinee.value);
                    for arm in arms {
                        let mut arm_held = held.clone();
                        arm_held.open.extend(
                            block_named(function, arm.target.target)?
                                .args
                                .iter()
                                .map(|arg| arg.value)
                                .filter(|value| self.lent.contains(value)),
                        );
                        pending.push((arm.target.target, arm_held));
                    }
                }
                terminator => {
                    let before = pending.len();
                    terminator.visit_successors(|edge| pending.push((edge.target, held.clone())));
                    if pending.len() == before {
                        return None;
                    }
                }
            }
        }
        // A release off these paths belongs to a copy this proposal misread.
        let all_copies = function
            .blocks
            .iter()
            .flat_map(|block| &block.ops)
            .filter(|op| self.released_copy(op).is_some())
            .count();
        (ended_copies == all_copies).then_some(())
    }

    /// The copy an operation releases, by value or through the local holding it.
    fn released_copy(&self, op: &SemOp) -> Option<ValueId> {
        match op.kind {
            SemOpKind::DestroyValue { ref value } => {
                self.lent.contains(&value.value).then_some(value.value)
            }
            SemOpKind::EndLifetime { place } => self.places.get(&place).map(|place| place.owner),
            _ => None,
        }
    }

    fn end_loan(&mut self, held: &mut Held, ops: &mut Vec<SemOp>) {
        while let Some(value) = held.switched.pop() {
            ops.push(self.end_borrow(value));
        }
        // Each path that ends the loan releases the collection for itself.
        for mut release in held.delayed.drain(..) {
            release.id = self.op();
            ops.push(release);
        }
    }

    fn end_borrow(&mut self, value: ValueId) -> SemOp {
        SemOp {
            id: self.op(),
            results: Vec::new(),
            kind: SemOpKind::EndBorrow {
                borrow: Operand { value },
            },
            provenance: crate::Provenance::Synthesized,
        }
    }

    fn op(&mut self) -> OpId {
        let id = OpId(self.next_op);
        self.next_op += 1;
        id
    }

    fn apply(mut self, function: &mut SemFunction, facts: &TypeFactTable) -> (u32, u32) {
        let blocks = std::mem::take(&mut self.blocks);
        for (id, edit) in std::mem::take(&mut self.edits) {
            if let Some(block) = function.blocks.get_mut(id.0 as usize) {
                edit.apply(&mut block.ops);
            }
        }
        let entries: BTreeSet<_> = self.lent.clone();
        for (id, ops) in blocks {
            if let Some(block) = function.blocks.get_mut(id.0 as usize) {
                block.ops = ops;
            }
        }
        let loan = |own: &mut OwnKind, ty: &ResolvedTy| {
            if let Ok(lent) = OwnKind::of_loan_result(ty, facts) {
                *own = lent;
            }
        };
        for block in &mut function.blocks {
            for arg in &mut block.args {
                if entries.contains(&arg.value) {
                    loan(&mut arg.own, &arg.ty);
                }
            }
            match &mut block.terminator {
                SemTerminator::RtCall {
                    family,
                    result: CallResult::Value(result),
                    ..
                } if block.id == self.site => {
                    if let Some(lending) = lending_family(*family) {
                        *family = lending;
                        loan(&mut result.own, &result.ty);
                    }
                }
                SemTerminator::SwitchVariant {
                    scrutinee, arms, ..
                } if entries.contains(&scrutinee.value) => {
                    for field in arms.iter_mut().flat_map(|arm| &mut arm.fields) {
                        loan(&mut field.own, &field.ty);
                    }
                }
                _ => {}
            }
        }
        if !self.places.is_empty() {
            self.read_locals_through_loan(function);
        }
        (self.next_value, self.next_op)
    }

    /// Replace the locals that named the copy with reads of the loan. Places are
    /// addressed by index, so the unused ones stay declared.
    fn read_locals_through_loan(&mut self, function: &mut SemFunction) {
        // Loans on the way down to a deep field, by the loan of that field.
        let mut steps: BTreeMap<ValueId, Vec<ValueId>> = BTreeMap::new();
        // A loan of the whole local is the element's own loan.
        let mut renamed: BTreeMap<ValueId, ValueId> = BTreeMap::new();
        // Loans a checked copy leaves for its successors to end.
        let mut inherited: Vec<(BlockId, Vec<ValueId>)> = Vec::new();
        for block in &mut function.blocks {
            let mut ops = Vec::with_capacity(block.ops.len());
            for mut op in std::mem::take(&mut block.ops) {
                match op.kind {
                    SemOpKind::AllocPlace { place } | SemOpKind::StoreInit { place, .. }
                        if self.places.contains_key(&place) => {}
                    SemOpKind::LoadBorrow { place } if self.places.contains_key(&place) => {
                        let (base, last, down) = self.descend(place, &op, &mut ops);
                        let result = op.results[0].id;
                        if let Some((shape, field)) = last {
                            op.kind = SemOpKind::AggregateProjectBorrow {
                                shape,
                                aggregate: base,
                                field,
                            };
                            ops.push(op);
                            steps.insert(result, down);
                        } else {
                            renamed.insert(result, base.value);
                        }
                    }
                    SemOpKind::LoadCopy { place } if self.places.contains_key(&place) => {
                        let (base, last, down) = self.descend(place, &op, &mut ops);
                        op.kind = copy_of(base, last);
                        ops.push(op);
                        for &value in down.iter().rev() {
                            ops.push(self.end_borrow(value));
                        }
                    }
                    SemOpKind::EndBorrow { ref borrow } => {
                        let ended = borrow.value;
                        if renamed.contains_key(&ended) {
                            continue;
                        }
                        ops.push(op);
                        for &value in steps.get(&ended).into_iter().flatten().rev() {
                            ops.push(self.end_borrow(value));
                        }
                    }
                    _ => ops.push(op),
                }
            }
            if let SemTerminator::Materialize {
                operation,
                normal,
                failure,
            } = &mut block.terminator
            {
                if let SemOpKind::LoadCopy { place } = operation.kind {
                    if self.places.contains_key(&place) {
                        let (base, last, down) = self.descend(place, operation, &mut ops);
                        operation.kind = copy_of(base, last);
                        inherited.push((normal.target, down.clone()));
                        inherited.push((failure.target, down));
                    }
                }
            }
            block.ops = ops;
        }
        for (target, down) in inherited {
            let ends: Vec<_> = down
                .iter()
                .rev()
                .map(|&value| self.end_borrow(value))
                .collect();
            if let Some(block) = function.blocks.get_mut(target.0 as usize) {
                block.ops.splice(0..0, ends);
            }
        }
        for block in &mut function.blocks {
            let rename = |_, operand: &mut Operand| {
                if let Some(&value) = renamed.get(&operand.value) {
                    operand.value = value;
                }
            };
            for op in &mut block.ops {
                op.visit_operands_mut(rename);
            }
            block.terminator.visit_operands_mut(rename);
        }
        for binding in &mut function.bindings {
            match binding.target {
                BindingTarget::Place(place) => {
                    if let Some(place) = self.places.get(&place) {
                        binding.target = BindingTarget::Value(place.owner);
                    }
                }
                BindingTarget::Value(value) => {
                    if let Some(&value) = renamed.get(&value) {
                        binding.target = BindingTarget::Value(value);
                    }
                }
            }
        }
    }

    /// Borrow down to the parent of a lent place's last field.
    fn descend(
        &mut self,
        place: PlaceId,
        reader: &SemOp,
        ops: &mut Vec<SemOp>,
    ) -> (Operand, Option<(AggregateShapeRef, u32)>, Vec<ValueId>) {
        let (mut next_value, mut next_op) = (self.next_value, self.next_op);
        let lent = &self.places[&place];
        let mut base = lent.owner;
        let mut down = Vec::new();
        let Some((last, parents)) = lent.path.split_last() else {
            return (Operand { value: base }, None, down);
        };
        for step in parents {
            let value = ValueId(next_value);
            ops.push(SemOp {
                id: OpId(next_op),
                results: vec![ValueDef {
                    id: value,
                    ty: step.ty.clone(),
                    own: OwnKind::Guaranteed,
                }],
                kind: SemOpKind::AggregateProjectBorrow {
                    shape: step.shape,
                    aggregate: Operand { value: base },
                    field: step.field,
                },
                provenance: reader.provenance.clone(),
            });
            next_value += 1;
            next_op += 1;
            down.push(value);
            base = value;
        }
        let last = Some((last.shape, last.field));
        (self.next_value, self.next_op) = (next_value, next_op);
        (Operand { value: base }, last, down)
    }
}

fn copy_of(base: Operand, field: Option<(AggregateShapeRef, u32)>) -> SemOpKind {
    match field {
        Some((shape, field)) => SemOpKind::AggregateProjectCopy {
            shape,
            aggregate: base,
            field,
        },
        None => SemOpKind::CopyValue { source: base },
    }
}

/// The local that holds a place.
fn root_local(function: &SemFunction, mut place: PlaceId) -> Option<PlaceId> {
    loop {
        let declared = function
            .places
            .get(place.0 as usize)
            .filter(|declared| declared.id == place)?;
        match declared.origin {
            PlaceOrigin::Aggregate {
                base: crate::PlaceBase::Place(base),
                ..
            } => place = base,
            _ => return Some(place),
        }
    }
}

fn block_named(function: &SemFunction, id: BlockId) -> Option<&SemBlock> {
    function
        .blocks
        .get(id.0 as usize)
        .filter(|block| block.id == id)
}

/// The value a collection operand is read through and every value it is
/// borrowed from, each with its type when the body owns it.
fn collection_owners(
    function: &SemFunction,
    collection: ValueId,
) -> BTreeMap<ValueId, Option<ResolvedTy>> {
    let mut parents = BTreeMap::new();
    let mut owned = BTreeMap::new();
    for block in &function.blocks {
        for op in block.operations() {
            for result in &op.results {
                if let Some(crate::PlaceBase::Value(parent)) = op.kind.borrow_parent() {
                    parents.insert(result.id, parent);
                }
                if result.own == OwnKind::Owned {
                    owned.insert(result.id, result.ty.clone());
                }
            }
        }
        for arg in block.args.iter().filter(|arg| arg.own == OwnKind::Owned) {
            owned.insert(arg.value, arg.ty.clone());
        }
        let mut lends = |target: BlockId, parent: ValueId| {
            for arg in block_named(function, target)
                .into_iter()
                .flat_map(|block| &block.args)
                .filter(|arg| arg.own == OwnKind::Guaranteed)
            {
                parents.insert(arg.value, parent);
            }
        };
        match &block.terminator {
            SemTerminator::RtCall {
                family,
                args,
                normal,
                ..
            } if matches!(
                family.semantic_contract().map(|contract| contract.result),
                Some(RuntimeResultEffect::Borrowed(_))
            ) =>
            {
                if let Some(parent) = args.first() {
                    lends(normal.target, parent.operand.value);
                }
            }
            SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } => {
                for arm in arms {
                    lends(arm.target.target, scrutinee.value);
                }
            }
            _ => {}
        }
    }
    let mut owners = BTreeMap::new();
    let mut next = Some(collection);
    while let Some(value) = next {
        if owners.insert(value, owned.get(&value).cloned()).is_some() {
            break;
        }
        next = parents.get(&value).copied();
    }
    owners
}

/// The first value and operation identities the body does not use.
pub(crate) fn next_identities(function: &SemFunction) -> (u32, u32) {
    let mut value = 0;
    let mut op = 0;
    for param in &function.params {
        value = value.max(param.value.0 + 1);
    }
    for block in &function.blocks {
        for arg in &block.args {
            value = value.max(arg.value.0 + 1);
        }
        for operation in block.operations() {
            op = op.max(operation.id.0 + 1);
            for result in &operation.results {
                value = value.max(result.id.0 + 1);
            }
        }
        block
            .terminator
            .visit_results(|result| value = value.max(result.id.0 + 1));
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
            op = op.max(id.0 + 1);
        }
    }
    (value, op)
}
