//! Type environment with lexical scoping.
//!
//! The type environment tracks variable bindings across nested scopes,
//! supporting let/var declarations and shadowing.

use crate::ty::Ty;
use hew_parser::ast::{Ident, Span, Symbol};
use indexmap::IndexMap;
use std::sync::Arc;

/// Checker-local identity for a lexical binding.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeBindingId(pub u32);

/// A projection path from a binding root down to a sub-place: one field name
/// per step.
///
/// Tuple element access (`t.0`) parses as a field access with a numeric field
/// name, so field names are the only step kind a place path has to carry.
/// The EMPTY path denotes the binding itself and is deliberately never stored
/// in [`Binding::moved_places`]: a whole-binding consume is
/// [`Binding::is_moved`], which every existing diagnostic already reads.
pub type PlacePath = Vec<String>;

/// One consumed strict sub-place of a binding.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MovedPlace {
    /// Projection steps from the binding root. Never empty.
    pub path: PlacePath,
    /// Where the consuming use happened, for error reporting.
    pub moved_at: Span,
}

/// Identity of one arm that reads an enum in the place that keeps it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LentArmId(u32);

/// A place an arm matched and nothing on the current path has refilled since.
///
/// Lowering empties the place when it selects the arm, if the arm gives a
/// payload away anywhere. That is known only once the arm's body is checked,
/// so the fact stays with the place until [`TypeEnv::pop_scope`] settles it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LentPlace {
    /// Projection steps from the binding root; empty for the whole binding.
    pub path: PlacePath,
    pub arm: LentArmId,
}

#[derive(Debug, Clone)]
struct LentArm {
    /// The binding whose place the arm matched.
    owner: TypeBindingId,
    /// Where the arm first gave a payload away.
    taken: Option<CaptureTakeSite>,
    /// The arm's names are out of scope, so `taken` is final.
    settled: bool,
}

type LentArms = rustc_hash::FxHashMap<LentArmId, LentArm>;

/// What reached a lent place before its arm gave the payload away.
#[derive(Debug, Clone)]
pub(crate) enum LentUseKind {
    /// Read the place `path` of the owner.
    Read { path: PlacePath },
    /// Left a body whose actor state the owner is, declared at `declaration`.
    Exit { declaration: Span },
    /// Called an actor method that may read the owner.
    ActorInput(crate::DefId),
}

/// A use of a place an arm lends. It stands only if the arm gives a payload
/// away, since lowering then empties the place where the arm begins.
#[derive(Debug, Clone)]
pub(crate) struct LentUse {
    pub(crate) owner: TypeBindingId,
    pub(crate) name: Ident,
    pub(crate) ty: Ty,
    pub(crate) lent: LentPlace,
    pub(crate) span: Span,
    pub(crate) kind: LentUseKind,
}

/// The move state of a binding, on the current path or in a snapshot.
struct MoveState<'state> {
    is_moved: &'state mut bool,
    moved_at: &'state mut Option<Span>,
    moved_places: &'state mut Vec<MovedPlace>,
    lent_places: &'state mut Vec<LentPlace>,
}

impl MoveState<'_> {
    /// Turn each place a settled arm took into a moved one, and forget those
    /// the arm only read.
    fn settle(self, arms: &LentArms) {
        let Self {
            is_moved,
            moved_at,
            moved_places,
            lent_places,
        } = self;
        lent_places.retain(|place| {
            let arm = &arms[&place.arm];
            if !arm.settled {
                return true;
            }
            let Some(taken) = &arm.taken else {
                return false;
            };
            if place.path.is_empty() {
                if !*is_moved {
                    *is_moved = true;
                    *moved_at = Some(taken.span.clone());
                }
            } else if !moved_places.iter().any(|moved| moved.path == place.path) {
                moved_places.push(MovedPlace {
                    path: place.path.clone(),
                    moved_at: taken.span.clone(),
                });
            }
            false
        });
    }
}

/// A place definitely re-initialized, on the current path, since the start of
/// each of the outermost `regions` active flow regions.
///
/// A use of a place that no entry covers observes the state the region began
/// with: [`TypeEnv::exit_loop`] checks those uses against the loop's back
/// edges, and an exit checks a deferred body's uses against its own state.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FreshPlace {
    /// Projection steps from the binding root; empty for the whole binding.
    pub path: PlacePath,
    /// Number of enclosing flow regions, outermost first, whose start
    /// precedes the re-initialization on this path.
    pub regions: usize,
}

/// How a use of one place collides with an already-consumed place.
///
/// The relation mirrors MIR's partial-move state (`AliasedIntoAggregate` /
/// `partial_projection`) so the two authorities agree on what a place move
/// means: sibling-field moves are independent, a whole-value use of a
/// partially-moved root is refused, and any re-use of a moved place or of
/// storage under it is refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PlaceConflict {
    /// The exact place was already consumed (`h.sock` after `h.sock`).
    Exact,
    /// The use lies UNDER a consumed place (`h.sock.fd` after `h.sock`).
    UnderMoved,
    /// The use is a whole-value use of a partially-moved place
    /// (`h` after `h.sock`).
    WholeOfPartial,
}

/// How a use of `path` collides with the unavailable place `gone`.
pub(crate) fn place_conflict(gone: &[String], path: &[String]) -> Option<PlaceConflict> {
    if gone == path {
        Some(PlaceConflict::Exact)
    } else if path_extends(path, gone) {
        Some(PlaceConflict::UnderMoved)
    } else if path_extends(gone, path) {
        Some(PlaceConflict::WholeOfPartial)
    } else {
        // Disjoint siblings: independent storage, independent owners.
        None
    }
}

/// Whether `path` is `prefix` or extends it.
fn path_extends(path: &[String], prefix: &[String]) -> bool {
    path.len() >= prefix.len() && path[..prefix.len()] == *prefix
}

/// Places privately replaced on both paths; overlapping parent/child entries
/// preserve the narrower place that is definitely independent on either path.
fn common_parameter_replacements(left: &[PlacePath], right: &[PlacePath]) -> Vec<PlacePath> {
    let mut common = Vec::new();
    for a in left {
        for b in right {
            let shared = if path_extends(a, b) {
                Some(a)
            } else if path_extends(b, a) {
                Some(b)
            } else {
                None
            };
            if let Some(path) = shared {
                if !common.contains(path) {
                    common.push(path.clone());
                }
            }
        }
    }
    common
}

/// Places fresh on both paths, each for the loops both paths agree on.
fn common_fresh_places(left: &[FreshPlace], right: &[FreshPlace]) -> Vec<FreshPlace> {
    let mut common: Vec<FreshPlace> = Vec::new();
    for a in left {
        for b in right {
            let path = if path_extends(&a.path, &b.path) {
                &a.path
            } else if path_extends(&b.path, &a.path) {
                &b.path
            } else {
                continue;
            };
            let regions = a.regions.min(b.regions);
            match common.iter_mut().find(|fresh| fresh.path == *path) {
                Some(fresh) => fresh.regions = fresh.regions.max(regions),
                None => common.push(FreshPlace {
                    path: path.clone(),
                    regions,
                }),
            }
        }
    }
    common
}

/// Uses a later iteration makes of places an earlier iteration left consumed
/// on some back edge, first per binding.
fn loop_carried_moves(
    region: &FlowRegion,
    back_edges: &[OwnershipSnapshot],
) -> Vec<LoopCarriedMove> {
    let mut carried: Vec<LoopCarriedMove> = Vec::new();
    for exposed in &region.exposed_uses {
        let PlaceUse::Read { projection_base } = exposed.kind else {
            continue;
        };
        if carried.iter().any(|known| known.binding == exposed.binding) {
            continue;
        }
        let Some(entry) = region.entry.get(exposed.binding) else {
            continue;
        };
        if entry.is_moved {
            continue;
        }
        let found = back_edges.iter().find_map(|edge| {
            let state = edge.get(exposed.binding)?;
            if state.is_moved {
                let conflict = if exposed.path.is_empty() {
                    PlaceConflict::Exact
                } else {
                    PlaceConflict::UnderMoved
                };
                return Some((Vec::new(), state.moved_at.clone(), conflict));
            }
            state.moved_places.iter().find_map(|moved| {
                if entry.moved_places.iter().any(|old| old.path == moved.path) {
                    return None;
                }
                let conflict = if moved.path == exposed.path {
                    PlaceConflict::Exact
                } else if path_extends(&exposed.path, &moved.path) {
                    PlaceConflict::UnderMoved
                } else if path_extends(&moved.path, &exposed.path) && !projection_base {
                    PlaceConflict::WholeOfPartial
                } else {
                    return None;
                };
                Some((moved.path.clone(), Some(moved.moved_at.clone()), conflict))
            })
        });
        if let Some((moved_path, moved_at, conflict)) = found {
            carried.push(LoopCarriedMove {
                binding: exposed.binding,
                use_path: exposed.path.clone(),
                use_span: exposed.span.clone(),
                moved_path,
                moved_at,
                conflict,
            });
        }
    }
    carried
}

/// Consume one strict sub-place of a binding.
fn move_binding_place(binding: &mut Binding, path: PlacePath, span: Span) {
    binding.capture_consumption = crate::ClosureCaptureConsumption::Consumed;
    binding.consumed_at.get_or_insert_with(|| span.clone());
    if !binding.moved_places.iter().any(|moved| moved.path == path) {
        binding.moved_places.push(MovedPlace {
            path,
            moved_at: span,
        });
    }
}

/// Re-initialize `binding` at `path`: the place gets a fresh owner, which
/// discharges every consumed place at or under it. The empty `path` also
/// clears the whole-binding move and its close obligation.
fn reinit_binding(binding: &mut Binding, path: &[String], regions: usize) {
    if regions > 0 {
        binding
            .loop_fresh
            .retain(|fresh| !path_extends(&fresh.path, path));
        binding.loop_fresh.push(FreshPlace {
            path: path.to_vec(),
            regions,
        });
    }
    if binding.is_param()
        && binding.parameter_ownership == ParameterOwnership::Borrow
        && !binding
            .parameter_replacements
            .iter()
            .any(|replacement| path_extends(path, replacement))
    {
        binding
            .parameter_replacements
            .retain(|replacement| !path_extends(replacement, path));
        binding.parameter_replacements.push(path.to_vec());
    }
    binding
        .moved_places
        .retain(|moved| !path_extends(&moved.path, path));
    binding
        .lent_places
        .retain(|lent| !path_extends(&lent.path, path));
    if path.is_empty() {
        binding.borrowed_value = false;
        binding.is_moved = false;
        binding.init_state = InitState::Assigned;
        binding.moved_at = None;
        // A fresh value carries a fresh close obligation.
        binding.released_at = None;
    }
}

/// Apply one deferred body's effect: its definite stores first, then the
/// moves and releases any path through it makes.
fn apply_binding_effect(binding: &mut Binding, effect: &BindingEffect, regions: usize) {
    for path in &effect.reinit {
        reinit_binding(binding, path, regions);
    }
    if effect.moved {
        binding.is_moved = true;
        binding.moved_at.clone_from(&effect.moved_at);
    }
    for place in &effect.moved_places {
        if !binding
            .moved_places
            .iter()
            .any(|old| old.path == place.path)
        {
            binding.moved_places.push(place.clone());
        }
    }
    if let Some(released_at) = &effect.released_at {
        binding.released_at = Some(released_at.clone());
    }
    if let Some(candidates) = &effect.value_candidates {
        if effect.reinit.iter().any(Vec::is_empty) {
            binding.value_candidates = candidates.clone();
        } else {
            binding.value_candidates.join(candidates.clone());
        }
    }
    if let Some(loan) = effect.borrowed_value {
        binding.borrowed_value = loan;
    }
}

/// What keeps the state `binding` holds at an exit from satisfying a deferred
/// body's use of it, if anything.
fn deferred_use_conflict(binding: &Binding, exposed: &ExposedUse) -> Option<DeferredConflictKind> {
    match exposed.kind {
        PlaceUse::Read { projection_base } => {
            if binding.is_moved {
                // The root's own read reports a whole-value move once.
                return exposed
                    .path
                    .is_empty()
                    .then(|| DeferredConflictKind::Moved {
                        moved_at: binding.moved_at.clone(),
                    });
            }
            binding.moved_places.iter().find_map(|moved| {
                let conflict = if moved.path == exposed.path {
                    PlaceConflict::Exact
                } else if path_extends(&exposed.path, &moved.path) {
                    PlaceConflict::UnderMoved
                } else if path_extends(&moved.path, &exposed.path) && !projection_base {
                    PlaceConflict::WholeOfPartial
                } else {
                    return None;
                };
                Some(DeferredConflictKind::Place {
                    path: exposed.path.clone(),
                    conflict,
                    moved_path: moved.path.clone(),
                    moved_at: moved.moved_at.clone(),
                })
            })
        }
        PlaceUse::Consume | PlaceUse::Release => {
            binding
                .released_at
                .clone()
                .map(|released_at| DeferredConflictKind::Released {
                    by: exposed.kind,
                    released_at,
                })
        }
        PlaceUse::ActorInput(method) => {
            if binding.is_moved {
                return binding
                    .moved_at
                    .clone()
                    .map(|moved_at| DeferredConflictKind::ActorInput {
                        method,
                        moved_path: Vec::new(),
                        moved_at,
                    });
            }
            binding
                .moved_places
                .first()
                .map(|moved| DeferredConflictKind::ActorInput {
                    method,
                    moved_path: moved.path.clone(),
                    moved_at: moved.moved_at.clone(),
                })
        }
    }
}

/// Written declaration sites retained by the lexical binding that owns them.
#[derive(Debug, Clone)]
pub struct BindingDeclaration {
    pub name_span: Span,
    pub keyword_span: Option<Span>,
    pub initializer_site: Option<usize>,
}

impl BindingDeclaration {
    #[must_use]
    pub fn mutable_fix(&self) -> Option<hew_parser::diagnostic::DiagnosticFix> {
        self.keyword_span.clone().map(|span| {
            hew_parser::diagnostic::DiagnosticFix::replace(
                "Change `let` to `var`",
                span,
                "var",
                hew_parser::diagnostic::Applicability::MaybeIncorrect,
            )
        })
    }
}

/// Where a closure body takes a captured value, and the name it takes: the
/// capture, or a name an arm bound out of a captured enum.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CaptureTakeSite {
    pub name: String,
    pub ty: Ty,
    pub span: Span,
    /// Whether `ty` implements `Clone`, so the body could take a copy instead.
    pub cloneable: bool,
}

/// A binding in the type environment.
#[derive(Debug, Clone)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is an independent fact the checker records about one binding"
)]
pub struct Binding {
    /// Stable checker-local identity for this lexical binding.
    pub id: TypeBindingId,
    pub(crate) value_candidates: crate::check::IndirectCallCandidates,
    /// The type of the bound value
    pub ty: Ty,
    /// Whether the binding is mutable (var vs let)
    pub is_mutable: bool,
    /// Whether this parameter declaration transfers ownership to the callee.
    pub parameter_ownership: ParameterOwnership,
    /// The parameter consumes without a written `consume`: a receive
    /// handler owns its message, so the source spells mutability `var`.
    pub consume_implied: bool,
    /// Parameter places definitely replaced by private values on this path.
    /// An empty path denotes replacement of the whole parameter binding.
    pub parameter_replacements: Vec<PlacePath>,
    /// The binding flow names a loan of a value with no independent copy.
    pub borrowed_value: bool,
    /// Whether the value has been moved (e.g., sent to an actor)
    pub is_moved: bool,
    pub init_state: InitState,
    /// Where the move happened, for error reporting
    pub moved_at: Option<Span>,
    /// Strict sub-places of this binding consumed on the current path.
    ///
    /// Separate from `is_moved` because consumption is a fact about a PLACE,
    /// not about a name: `await a.take(h.sock)` transfers the socket out of
    /// `h` while leaving `h`'s other fields perfectly usable. Keyed by
    /// projection path so sibling fields stay independent.
    pub moved_places: Vec<MovedPlace>,
    /// Places a live arm reads its payload out of. See [`LentPlace`].
    pub lent_places: Vec<LentPlace>,
    /// The first consuming use of this binding or one of its places on any
    /// path. Unlike `moved_at`, re-initialization and ownership restores
    /// leave it set: an actor handler that consumes a state field and stores
    /// a replacement still leaves the seat empty between the two.
    pub consumed_at: Option<Span>,
    /// Where an affine resource's explicit `close` discharged its implicit
    /// scope-exit obligation. Unlike a move, discharge leaves the handle bits
    /// readable so non-consuming operations can report a closed-handle error;
    /// a second consuming operation is still rejected.
    pub released_at: Option<Span>,
    /// Places re-initialized since enclosing loop heads on the current path.
    pub loop_fresh: Vec<FreshPlace>,
    /// Count of read accesses (incremented by lookup, decremented by `unmark_used`).
    pub read_count: u32,
    /// Count of reads that observe the binding's value rather than resolve a
    /// mutation of it. A read taken while [`TypeEnv::begin_mutation`] names
    /// this binding is part of the mutation (`n = n + 1`, `v.push(x)`), not an
    /// observation of its result, so it does not count here.
    pub observing_reads: u32,
    /// Whether the binding has been reassigned, and whether anything read the
    /// result. See [`MutationState`].
    pub mutation: MutationState,
    /// Any-path consuming use while checking the current closure body.
    /// This is a body capability fact, independent of the current path's moves.
    pub(crate) capture_consumption: crate::ClosureCaptureConsumption,
    /// The first take behind `capture_consumption` in the current closure body.
    pub(crate) capture_take: Option<CaptureTakeSite>,
    /// Source span of the definition, for diagnostics. None for synthetic bindings.
    pub def_span: Option<Span>,
    /// Exact written sites for diagnostic edits; absent for synthetic bindings.
    pub declaration: Option<BindingDeclaration>,
    /// Source span used **only** for outer-scope shadowing classification
    /// (see `check_shadowing`), independent of `def_span`.
    ///
    /// Almost always mirrors `def_span`. The one deliberate exception is
    /// user-visible function/method/init/hook parameters: they keep
    /// `def_span: None` (so they stay exempt from the `UnusedVariable` /
    /// `NeverMutated` scope-exit lints in `pop_scope_with_warnings`, which
    /// only consider bindings with a `def_span`), while still needing a real
    /// span here so a nested local that shadows a parameter is classified as
    /// "shadows a user-visible outer binding" (warning) rather than
    /// "shadows a synthetic binding" (hard error) — see `define_param_with_span`.
    pub shadow_span: Option<Span>,
    /// Where this binding came from: a parameter, a user-written local, or a
    /// compiler-synthesized binding.
    ///
    /// Receiver parameters retain their distinct caller-visible write-back
    /// contract; ordinary mutable value parameters use private storage.
    pub origin: BindingOrigin,
    /// The source arm of a `select` with an `after` timer that is this task's
    /// first read, taken in the loop iteration that defined the task. When it
    /// stays the only read, a timer win leaves the task running unjoined.
    pub timed_select_arm: Option<Span>,
}

pub use hew_parser::ast::ParameterOwnership;

/// How far a binding's mutation has travelled.
///
/// Two facts that only make sense together: a binding nothing ever wrote has
/// no mutation to observe, and a `var` parameter left at
/// [`MutationState::Unobserved`] at scope exit wrote into a copy nobody reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MutationState {
    /// Never reassigned — a `var` that could be a `let`.
    Unwritten,
    /// Written, and nothing has read the result since.
    Unobserved,
    /// Written, and a later read observed the result.
    Observed,
}

/// What produced a [`Binding`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BindingOrigin {
    /// A compiler-synthesized binding with no source declaration.
    Synthetic,
    /// A user-written `let` / `var` local, or a pattern-bound name.
    Local,
    /// A function / method / init / hook / closure parameter.
    Parameter,
    /// A method receiver parameter. Receivers have caller-visible write-back
    /// semantics and are exempt from ordinary by-value parameter guards.
    ReceiverParameter,
    /// An actor state field initialized by its `init` body.
    DeferredField,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InitState {
    Unassigned,
    Assigned,
}

impl OwnershipState {
    fn move_state(&mut self) -> MoveState<'_> {
        MoveState {
            is_moved: &mut self.is_moved,
            moved_at: &mut self.moved_at,
            moved_places: &mut self.moved_places,
            lent_places: &mut self.lent_places,
        }
    }
}

impl Binding {
    /// The first place of this binding the current path took, and where.
    pub(crate) fn first_moved_place(&self) -> Option<(PlacePath, Span)> {
        if self.is_moved {
            return Some((PlacePath::new(), self.moved_at.clone()?));
        }
        let moved = self.moved_places.first()?;
        Some((moved.path.clone(), moved.moved_at.clone()))
    }

    fn move_state(&mut self) -> MoveState<'_> {
        MoveState {
            is_moved: &mut self.is_moved,
            moved_at: &mut self.moved_at,
            moved_places: &mut self.moved_places,
            lent_places: &mut self.lent_places,
        }
    }

    /// Whether this binding is a deferred actor init field.
    #[must_use]
    pub fn deferred_init(&self) -> bool {
        matches!(self.origin, BindingOrigin::DeferredField)
    }

    /// Whether the binding has been reassigned since it was defined.
    #[must_use]
    pub fn is_written(&self) -> bool {
        self.mutation != MutationState::Unwritten
    }

    /// Whether this binding is a function parameter.
    #[must_use]
    pub fn is_param(&self) -> bool {
        matches!(
            self.origin,
            BindingOrigin::Parameter | BindingOrigin::ReceiverParameter
        )
    }

    /// Whether this binding is a method receiver parameter.
    #[must_use]
    pub fn is_receiver(&self) -> bool {
        self.origin == BindingOrigin::ReceiverParameter
    }
}

/// The move, release and parameter-replacement facts tracked per execution path.
///
/// This is the canonical flow-sensitive ownership state. `read_count`
/// and `mutation` are any-path lint accumulators (unused / never-mutated /
/// lost mutation) and
/// deliberately stay outside the snapshot: restoring them per branch arm would
/// erase reads and writes that genuinely happened.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OwnershipState {
    pub(crate) value_candidates: crate::check::IndirectCallCandidates,
    /// Parameter places definitely replaced by private values on this path.
    pub parameter_replacements: Vec<PlacePath>,
    /// The binding flow names a loan of a value with no independent copy.
    pub borrowed_value: bool,
    /// Whether the value has been moved on this path.
    pub is_moved: bool,
    pub init_state: InitState,
    /// Where the move happened, for error reporting.
    pub moved_at: Option<Span>,
    /// Strict sub-places consumed on this path.
    pub moved_places: Vec<MovedPlace>,
    /// See [`Binding::lent_places`].
    pub lent_places: Vec<LentPlace>,
    /// Where the close obligation was discharged on this path.
    pub released_at: Option<Span>,
    /// See [`Binding::loop_fresh`].
    pub loop_fresh: Vec<FreshPlace>,
}

/// Which way a `break` or `continue` leaves the current iteration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LoopEdge {
    /// Leaves the loop.
    Break,
    /// Returns to the loop head for another iteration.
    Continue,
}

/// What a use needs from the place it names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PlaceUse {
    /// Reads the place's value. `projection_base` marks a use that only
    /// projects through the place (`r` in `r.a`).
    Read { projection_base: bool },
    /// Moves the whole binding out; a closed resource cannot move.
    Consume,
    /// Discharges the resource's close obligation.
    Release,
    /// Calls an actor method that reads this state field.
    ActorInput(crate::DefId),
}

/// A use of a binding that observes the state its flow region began with:
/// nothing since the region's start re-initialized the place on this path.
#[derive(Debug, Clone)]
struct ExposedUse {
    binding: TypeBindingId,
    path: PlacePath,
    span: Span,
    kind: PlaceUse,
}

/// A value an iteration consumes that a later iteration uses again.
#[derive(Debug, Clone)]
pub struct LoopCarriedMove {
    /// The binding the earlier iteration consumed.
    pub binding: TypeBindingId,
    /// The used place, relative to the binding.
    pub use_path: PlacePath,
    /// The later iteration's use.
    pub use_span: Span,
    /// The consumed place; empty when the whole binding moved.
    pub moved_path: PlacePath,
    /// Where the earlier iteration consumed it.
    pub moved_at: Option<Span>,
    /// How the use collides with the consumed place.
    pub conflict: PlaceConflict,
}

/// Ownership facts a loop's exit reports.
#[derive(Debug, Default)]
pub struct LoopExit {
    /// Deferred init fields whose initialization differs between paths.
    pub deferred_init_conflicts: Vec<TypeBindingId>,
    /// Reaching live values hidden by the merged unavailable-place facts.
    pub cleanup: Vec<Binding>,
    /// Values an iteration consumes and the next iteration uses again.
    pub carried_moves: Vec<LoopCarriedMove>,
    pub(crate) value_candidates: Vec<(
        (crate::check::SpanKey, TypeBindingId),
        crate::check::IndirectCallCandidates,
    )>,
}

/// A region whose starting state later control flow observes again: a loop
/// body, which the next iteration enters with its back-edge state, or a
/// deferred body, which every exit of its scope runs with that exit's state.
#[derive(Debug, Clone)]
struct FlowRegion {
    /// The lexical depth when the region began.
    floor: usize,
    entry: OwnershipSnapshot,
    /// Uses of entry bindings not covered by a re-initialization since the
    /// region began, first per place and use.
    exposed_uses: Vec<ExposedUse>,
    kind: RegionKind,
}

#[derive(Debug, Clone)]
enum RegionKind {
    Loop(Box<LoopFrame>),
    /// A deferred body.
    Defer,
}

#[derive(Debug, Clone)]
struct LoopFrame {
    candidate_site: crate::check::SpanKey,
    label: Option<String>,
    /// `break` edges.
    exits: Vec<OwnershipSnapshot>,
    /// `continue` edges.
    back_edges: Vec<OwnershipSnapshot>,
    /// The state a `while` condition leaves on the first iteration. The loop
    /// leaves normally only where that condition fails, so its moves apply to
    /// every normal exit.
    condition: Option<OwnershipSnapshot>,
    /// Each visible binding's `observing_reads` when the body opened, so
    /// [`TypeEnv::exit_loop`] can tell a body that observed the binding from
    /// one that only mutated it.
    observing_reads: IndexMap<TypeBindingId, u32>,
}

impl FlowRegion {
    fn loop_frame(&self) -> Option<&LoopFrame> {
        match &self.kind {
            RegionKind::Loop(frame) => Some(frame),
            RegionKind::Defer => None,
        }
    }

    /// Whether a `break` or `continue` naming `label` targets this region.
    fn is_loop_target(&self, label: Option<&str>) -> bool {
        self.loop_frame()
            .is_some_and(|frame| label.is_none() || frame.label.as_deref() == label)
    }
}

/// What a deferred body does to the bindings it can see, recorded once when
/// the defer is registered and applied at every exit that runs it.
///
/// The body is checked once, from a state where every visible binding holds
/// its value, so its uses and effects name binding identities: an exit never
/// resolves the body's spellings again against the bindings in scope there.
#[derive(Debug, Default)]
pub struct DeferredAction {
    /// A `defer err` action, which runs only on a failure exit.
    failure_only: bool,
    /// Uses of outer bindings that observe the state the exit hands over.
    uses: Vec<ExposedUse>,
    /// The body's effect on each outer binding it changes.
    effects: Vec<(TypeBindingId, BindingEffect)>,
}

/// One deferred body's effect on one outer binding. A place is re-initialized
/// only when every path through the body stores it; a move or a release on
/// any path leaves the place unavailable.
#[derive(Debug, Default)]
struct BindingEffect {
    reinit: Vec<PlacePath>,
    moved: bool,
    moved_at: Option<Span>,
    moved_places: Vec<MovedPlace>,
    released_at: Option<Span>,
    value_candidates: Option<crate::check::IndirectCallCandidates>,
    borrowed_value: Option<bool>,
}

/// A deferred body's use that the state at an exit cannot satisfy.
#[derive(Debug)]
pub(crate) struct DeferredConflict {
    pub binding: TypeBindingId,
    pub name: Ident,
    pub ty: Ty,
    /// The deferred body's use.
    pub span: Span,
    pub kind: DeferredConflictKind,
}

#[derive(Debug)]
pub(crate) enum DeferredConflictKind {
    /// The whole binding moved out.
    Moved { moved_at: Option<Span> },
    /// The used place collides with a consumed place.
    Place {
        path: PlacePath,
        conflict: PlaceConflict,
        moved_path: PlacePath,
        moved_at: Span,
    },
    /// The resource was already closed.
    Released { by: PlaceUse, released_at: Span },
    /// An actor method reads a state field that is not whole.
    ActorInput {
        method: crate::DefId,
        moved_path: PlacePath,
        moved_at: Span,
    },
}

/// The deferred actions one lexical scope has registered, and the bindings a
/// same-scope redeclaration hid from them. A hidden binding keeps its storage
/// until the scope ends, and the actions registered before it was hidden
/// still name it.
#[derive(Debug, Default, Clone)]
struct DeferFrame {
    actions: Vec<Arc<DeferredAction>>,
    hidden: Vec<(Ident, Binding)>,
    /// Every binding a later one of the same name replaced in this scope.
    /// Its value stays where it is until the scope ends.
    shadowed: Vec<(Ident, Binding)>,
    /// Arms whose names this scope holds.
    arms: Vec<LentArmId>,
}

/// Ownership state of every visible binding at one point in the control flow.
///
/// Captured at a branch entry and at each arm's exit so alternative-execution
/// constructs can restore per arm and merge at the join, instead of threading
/// one arm's exit state into the next arm.
#[derive(Debug, Clone, Default)]
pub struct OwnershipSnapshot {
    states: IndexMap<TypeBindingId, OwnershipState>,
}

impl OwnershipSnapshot {
    /// The recorded state for `id`, if the binding existed when the snapshot
    /// was taken.
    #[must_use]
    pub fn get(&self, id: TypeBindingId) -> Option<&OwnershipState> {
        self.states.get(&id)
    }

    /// Number of bindings recorded.
    #[must_use]
    pub fn len(&self) -> usize {
        self.states.len()
    }

    /// Whether no bindings were visible when this snapshot was taken.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.states.is_empty()
    }
}

/// Path facts retained when a diagnostic union makes a value unavailable.
#[derive(Debug, Default)]
pub struct OwnershipJoin {
    /// Bindings whose initialization differs across reaching paths.
    pub conflicts: Vec<TypeBindingId>,
    /// Reaching live values hidden by the merged unavailable-place facts.
    pub cleanup: Vec<Binding>,
}

/// A diagnostic about a binding discovered at scope exit.
#[derive(Debug)]
pub struct ScopeWarning {
    /// The variable name
    pub name: String,
    /// Source span of the definition
    pub span: Span,
    /// What kind of warning
    pub kind: ScopeWarningKind,
    /// The bound value's type, so the diagnostic layer can suppress the
    /// unused-binding lint for RAII handle types (their drop is the use).
    pub ty: Ty,
    pub declaration: Option<BindingDeclaration>,
}

/// The kind of scope-level warning.
#[derive(Debug)]
pub enum ScopeWarningKind {
    /// Variable defined but never read
    Unused,
    /// Declared `var` but never reassigned — could be `let`
    NeverMutated,
    /// A by-value `var` parameter was mutated and nothing ever read the
    /// result: the callee owns the copy, so the write reached nobody.
    VarParamMutationLost,
    /// A forked task's only consumer is a timed `select`; `span` is its arm.
    TaskOutlivesTimedSelect,
}

/// Lexically-scoped type environment.
///
/// Maintains a stack of scopes, where each scope maps names to bindings.
/// Lookup walks from innermost to outermost scope.
#[derive(Debug, Clone, Default)]
pub struct TypeEnv {
    scopes: Vec<IndexMap<Ident, Binding>>,
    /// Deferred actions registered in each lexical scope, parallel to `scopes`.
    deferred_scopes: Vec<DeferFrame>,
    /// Active loop bodies and deferred bodies, outermost first.
    regions: Vec<FlowRegion>,
    initialization_floors: Vec<usize>,
    /// The lexical floor of each active `scope within` body, outermost first.
    /// A task defined at or above a floor is cancelled by that deadline.
    deadline_scope_floors: Vec<usize>,
    /// The binding whose mutation is currently being checked, if any. Reads
    /// taken while it is set resolve or feed that mutation (`n = n + 1`), so
    /// they do not count as observations of its result.
    mutation_root: Option<TypeBindingId>,
    lent_arms: LentArms,
    /// Uses of lent places whose arms are still being checked.
    lent_uses: Vec<LentUse>,
    /// Uses that found a place its arm took, for the checker to report.
    refused_uses: Vec<(LentUse, CaptureTakeSite)>,
    /// The first identity of the current body: an earlier one is a capture.
    body_start: u32,
    next_binding_id: u32,
    binding_limit: Option<u32>,
}

/// A lexical scope lifted off the stack while a sibling branch is checked.
#[derive(Debug)]
pub struct SuspendedScope {
    bindings: IndexMap<Ident, Binding>,
    defers: DeferFrame,
}

impl TypeEnv {
    /// Create a new empty environment with one scope.
    #[must_use]
    pub fn new() -> Self {
        Self {
            scopes: vec![IndexMap::new()],
            deferred_scopes: vec![DeferFrame::default()],
            regions: Vec::new(),
            initialization_floors: Vec::new(),
            deadline_scope_floors: Vec::new(),
            mutation_root: None,
            lent_arms: LentArms::default(),
            lent_uses: Vec::new(),
            refused_uses: Vec::new(),
            body_start: 0,
            next_binding_id: 0,
            binding_limit: None,
        }
    }

    pub(crate) fn use_binding_range(
        &mut self,
        range: std::ops::Range<u32>,
    ) -> std::ops::Range<u32> {
        let old = self.next_binding_id..self.binding_limit.unwrap_or(u32::MAX);
        self.next_binding_id = range.start;
        self.binding_limit = Some(range.end);
        old
    }

    fn next_binding_id(&mut self) -> TypeBindingId {
        assert!(
            self.binding_limit
                .is_none_or(|limit| self.next_binding_id < limit),
            "checker binding range exhausted"
        );
        let id = TypeBindingId(self.next_binding_id);
        self.next_binding_id = self
            .next_binding_id
            .checked_add(1)
            .expect("checker binding id overflow");
        id
    }

    /// Push a new scope onto the stack.
    pub fn push_scope(&mut self) {
        self.scopes.push(IndexMap::new());
        self.deferred_scopes.push(DeferFrame::default());
    }

    /// Pop the current scope from the stack.
    ///
    /// # Panics
    /// Panics if there are no scopes to pop.
    pub fn pop_scope(&mut self) {
        self.scopes.pop().expect("cannot pop empty scope stack");
        let frame = self
            .deferred_scopes
            .pop()
            .expect("cannot pop empty defer-scope stack");
        self.settle_arms(&frame.arms);
    }

    /// Open an arm in the current scope that reads the place `path` of
    /// `owner` in place.
    pub(crate) fn lend_place(&mut self, owner: TypeBindingId, path: PlacePath) -> LentArmId {
        let arm = LentArmId(self.next_binding_id().0);
        self.lent_arms.insert(
            arm,
            LentArm {
                owner,
                taken: None,
                settled: false,
            },
        );
        if let Some(frame) = self.deferred_scopes.last_mut() {
            frame.arms.push(arm);
        }
        if let Some(binding) = self.binding_by_id_mut(owner) {
            binding.lent_places.push(LentPlace { path, arm });
        }
        arm
    }

    /// Record that `arm` gives away a payload of `owner`. The place is empty
    /// from here on unless this path has refilled it since the arm began.
    pub(crate) fn take_lent_place(
        &mut self,
        owner: TypeBindingId,
        path: &[String],
        arm: LentArmId,
        site: CaptureTakeSite,
    ) {
        let span = site.span.clone();
        if let Some(arm) = self.lent_arms.get_mut(&arm) {
            arm.taken.get_or_insert(site);
        }
        let Some(binding) = self.binding_by_id_mut(owner) else {
            return;
        };
        binding.consumed_at.get_or_insert_with(|| span.clone());
        let lent = binding.lent_places.len();
        binding.lent_places.retain(|place| place.arm != arm);
        if binding.lent_places.len() != lent {
            self.move_by_id(owner, path.to_vec(), span);
        }
    }

    /// The payload an arm gave away at `span` out of `owner`.
    pub(crate) fn payload_taken_at(
        &self,
        owner: TypeBindingId,
        span: &Span,
    ) -> Option<&CaptureTakeSite> {
        self.lent_arms
            .values()
            .filter(|arm| arm.owner == owner)
            .filter_map(|arm| arm.taken.as_ref())
            .find(|taken| taken.span == *span)
    }

    /// Note a use of `owner` that finds `lent` empty if its arm takes.
    pub(crate) fn note_lent_use(
        &mut self,
        owner: TypeBindingId,
        lent: LentPlace,
        span: &Span,
        kind: LentUseKind,
    ) {
        let Some((name, binding)) = self.binding_name_by_id(owner) else {
            return;
        };
        self.lent_uses.push(LentUse {
            owner,
            name: *name,
            ty: binding.ty.clone(),
            lent,
            span: span.clone(),
            kind,
        });
    }

    /// Note a read of the place `path` of `owner` that collides with a lent
    /// one. `projection_base` marks a read that only projects further.
    pub(crate) fn note_lent_read(
        &mut self,
        owner: TypeBindingId,
        path: &[String],
        span: &Span,
        projection_base: bool,
    ) {
        let Some(binding) = self.binding_by_id(owner) else {
            return;
        };
        let lent: Vec<_> = binding
            .lent_places
            .iter()
            .filter(|lent| {
                // The root's own read reports a whole-value move once.
                (!lent.path.is_empty() || path.is_empty())
                    && place_conflict(&lent.path, path).is_some_and(|conflict| {
                        conflict != PlaceConflict::WholeOfPartial || !projection_base
                    })
            })
            .cloned()
            .collect();
        for lent in lent {
            let kind = LentUseKind::Read {
                path: path.to_vec(),
            };
            self.note_lent_use(owner, lent, span, kind);
        }
    }

    /// Uses the arms that ended since the last call refuse, with the take that
    /// emptied the place each one found.
    pub(crate) fn take_refused_uses(&mut self) -> Vec<(LentUse, CaptureTakeSite)> {
        std::mem::take(&mut self.refused_uses)
    }

    /// The places of `binding` an arm of the current body lends.
    pub(crate) fn places_lent_here(&self, binding: &Binding) -> Vec<LentPlace> {
        binding
            .lent_places
            .iter()
            .filter(|lent| lent.arm.0 >= self.body_start)
            .cloned()
            .collect()
    }

    /// Retire arms whose names went out of scope: every place one of them took
    /// is empty on each path that has not refilled it.
    fn settle_arms(&mut self, arms: &[LentArmId]) {
        if arms.is_empty() {
            return;
        }
        for arm in arms {
            if let Some(arm) = self.lent_arms.get_mut(arm) {
                arm.settled = true;
            }
        }
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            binding.move_state().settle(&self.lent_arms);
        }
        for used in std::mem::take(&mut self.lent_uses) {
            let arm = &self.lent_arms[&used.lent.arm];
            if !arm.settled {
                self.lent_uses.push(used);
            } else if let Some(taken) = &arm.taken {
                self.refused_uses.push((used, taken.clone()));
            }
        }
    }

    /// `snapshot` with the arms that ended since it was taken settled.
    fn settled_snapshot(&self, snapshot: &OwnershipSnapshot) -> OwnershipSnapshot {
        let mut snapshot = snapshot.clone();
        for state in snapshot.states.values_mut() {
            state.move_state().settle(&self.lent_arms);
        }
        snapshot
    }

    /// Lift the innermost scope off the stack, bindings and defers intact,
    /// so a sibling branch can be checked first; [`Self::resume_scope`] puts
    /// it back with the same binding identities.
    ///
    /// # Panics
    /// Panics if there are no scopes to suspend.
    pub fn suspend_scope(&mut self) -> SuspendedScope {
        SuspendedScope {
            bindings: self.scopes.pop().expect("cannot suspend empty scope stack"),
            defers: self
                .deferred_scopes
                .pop()
                .expect("cannot suspend empty defer-scope stack"),
        }
    }

    /// Re-enter a scope lifted by [`Self::suspend_scope`].
    pub fn resume_scope(&mut self, scope: SuspendedScope) {
        self.scopes.push(scope.bindings);
        self.deferred_scopes.push(scope.defers);
    }

    /// Register a deferred action in the current lexical scope.
    ///
    /// Returns `false` only if the environment's scope stacks are inconsistent;
    /// callers turn that invariant failure into a fail-closed diagnostic.
    pub fn register_defer(&mut self, action: Arc<DeferredAction>) -> bool {
        let Some(frame) = self.deferred_scopes.last_mut() else {
            return false;
        };
        frame.actions.push(action);
        true
    }

    /// Whether any deferred action is pending in an enclosing scope.
    #[must_use]
    pub fn has_pending_defers(&self) -> bool {
        self.deferred_scopes
            .iter()
            .any(|frame| !frame.actions.is_empty())
    }

    /// Deferred actions run by the current scope's normal exit, in runtime
    /// order (innermost registration first).
    #[must_use]
    pub fn current_scope_defers(&self) -> Vec<Arc<DeferredAction>> {
        self.deferred_scopes
            .last()
            .into_iter()
            .flat_map(|frame| frame.actions.iter().rev())
            .filter(|action| !action.failure_only)
            .cloned()
            .collect()
    }

    /// Deferred actions run by a function-return edge, in runtime order:
    /// innermost scope first, LIFO within each scope. A failure edge also
    /// runs the `defer err` actions.
    #[must_use]
    pub fn return_edge_defers(&self, failure: bool) -> Vec<Arc<DeferredAction>> {
        self.deferred_scopes
            .iter()
            .rev()
            .flat_map(|frame| frame.actions.iter().rev())
            .filter(|action| failure || !action.failure_only)
            .cloned()
            .collect()
    }

    /// Record the lexical scope depth immediately before a loop body opens.
    pub fn enter_loop(&mut self, label: Option<&str>, site: &crate::check::SpanKey) {
        let observing_reads = self
            .scopes
            .iter()
            .flat_map(IndexMap::values)
            .map(|binding| (binding.id, binding.observing_reads))
            .collect();
        self.regions.push(FlowRegion {
            floor: self.deferred_scopes.len(),
            entry: self.ownership_snapshot(),
            exposed_uses: Vec::new(),
            kind: RegionKind::Loop(Box::new(LoopFrame {
                candidate_site: site.clone(),
                label: label.map(str::to_string),
                exits: Vec::new(),
                back_edges: Vec::new(),
                condition: None,
                observing_reads,
            })),
        });
        // Calls checked before a write must also see replacements from later
        // iterations. Exit joins the entry with the actual checked back edges.
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            if binding.is_mutable {
                binding.value_candidates = crate::check::IndirectCallCandidates {
                    known: vec![crate::check::CallableCandidate::LoopInput {
                        site: site.clone(),
                        binding: binding.id,
                    }],
                    may_be_unknown: false,
                };
            }
        }
    }

    /// Note a read of `name` at `path` for every enclosing flow region whose
    /// starting state the read may observe: the binding existed when that
    /// region began and nothing on this path has re-initialized the place
    /// since.
    pub fn note_place_use(
        &mut self,
        name: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
        projection_base: bool,
    ) {
        self.note_use(name, path, span, PlaceUse::Read { projection_base });
    }

    /// Note a use of `name` at `path` for the enclosing flow regions. Only a
    /// deferred body checks uses other than reads against its exit states.
    pub(crate) fn note_use(
        &mut self,
        name: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
        kind: PlaceUse,
    ) {
        if let Some(id) = self.lookup_ref(name).map(|binding| binding.id) {
            self.note_use_by_id(id, path, span, kind);
        }
    }

    pub(crate) fn note_use_by_id(
        &mut self,
        id: TypeBindingId,
        path: &[String],
        span: &Span,
        kind: PlaceUse,
    ) {
        if self.regions.is_empty() {
            return;
        }
        let Some(binding) = self.binding_by_id(id) else {
            return;
        };
        let fresh_regions = binding
            .loop_fresh
            .iter()
            .filter(|fresh| path_extends(path, &fresh.path))
            .map(|fresh| fresh.regions)
            .max()
            .unwrap_or(0);
        for region in self.regions.iter_mut().skip(fresh_regions) {
            if region.entry.get(id).is_none()
                || (matches!(region.kind, RegionKind::Loop(_))
                    && !matches!(kind, PlaceUse::Read { .. }))
                || region.exposed_uses.iter().any(|exposed| {
                    exposed.binding == id && exposed.path == path && exposed.kind == kind
                })
            {
                continue;
            }
            region.exposed_uses.push(ExposedUse {
                binding: id,
                path: path.to_vec(),
                span: span.clone(),
                kind,
            });
        }
    }

    /// Record the state the innermost loop's `while` condition leaves.
    pub fn note_loop_condition(&mut self) {
        let state = self.ownership_snapshot();
        if let Some(RegionKind::Loop(frame)) =
            self.regions.last_mut().map(|region| &mut region.kind)
        {
            frame.condition = Some(state);
        }
    }

    /// Retain the ownership state of an early loop edge before later source
    /// traversal can reinitialize places on a different path.
    pub fn record_loop_exit(&mut self, label: Option<&str>, edge: LoopEdge) {
        let state = self.ownership_snapshot();
        if let Some(RegionKind::Loop(frame)) = self
            .regions
            .iter_mut()
            .rev()
            .find(|region| region.is_loop_target(label))
            .map(|region| &mut region.kind)
        {
            match edge {
                LoopEdge::Break => frame.exits.push(state),
                LoopEdge::Continue => frame.back_edges.push(state),
            }
        }
    }

    /// Retire the innermost loop boundary.
    ///
    /// # Panics
    ///
    /// Panics if no loop boundary is active, which indicates an unbalanced
    /// checker traversal.
    ///
    /// `body_completes` says whether the end of the body is reachable; when it
    /// is, its state is a back edge alongside every `continue`.
    pub fn exit_loop(&mut self, body_completes: bool) -> LoopExit {
        let region = self
            .regions
            .pop()
            .expect("cannot exit loop with no active loop boundary");
        let RegionKind::Loop(mut frame) = region.kind.clone() else {
            panic!("innermost flow region is not a loop");
        };
        let completion = self.ownership_snapshot();
        if body_completes {
            frame.back_edges.push(completion.clone());
        }
        for edge in &mut frame.back_edges {
            *edge = self.settled_snapshot(edge);
        }
        let site = &frame.candidate_site;
        let value_candidates = region.entry.states.iter().map(|(id, entry)| {
                let mut candidates = entry.value_candidates.clone();
                for edge in &frame.back_edges {
                    if let Some(state) = edge.states.get(id) {
                        candidates.join(state.value_candidates.clone());
                    }
                }
                candidates.known.retain(|candidate| !matches!(candidate,
                    crate::check::CallableCandidate::LoopInput { site: other, binding } if other == site && binding == id));
                ((site.clone(), *id), candidates)
            }).collect();
        let carried_moves = loop_carried_moves(&region, &frame.back_edges);
        // Conservatively include zero iterations, normal body completion and
        // early edges. They all use the same ownership join as branch arms.
        if let Some(condition) = frame.condition.take() {
            // Each normal exit runs the condition once more and leaves where
            // it fails, with whatever the condition took.
            frame.exits.push(condition.clone());
            for edge in std::iter::once(completion.clone()).chain(frame.back_edges.drain(..)) {
                self.restore_ownership(&edge);
                self.apply_pattern_moves(&region.entry, &condition);
                frame.exits.push(self.ownership_snapshot());
            }
            self.restore_ownership(&completion);
        } else {
            frame.exits.push(region.entry.clone());
            frame.exits.push(completion);
            frame.exits.append(&mut frame.back_edges);
        }
        // A loop body that both observed and mutated the binding observes its
        // own writes on the next iteration, even when the source reads before
        // it writes. Traversal sees the body once, so credit the observation
        // here rather than leaving the write looking lost.
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            let floor = frame.observing_reads.get(&binding.id).copied();
            if binding.mutation == MutationState::Unobserved
                && floor.is_some_and(|floor| binding.observing_reads > floor)
            {
                binding.mutation = MutationState::Observed;
            }
        }
        let join = self.merge_ownership(&region.entry, &frame.exits);
        // A re-initialization inside this loop's body is not one since the
        // head of a loop that is no longer active.
        let depth = self.regions.len();
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            for fresh in &mut binding.loop_fresh {
                fresh.regions = fresh.regions.min(depth);
            }
            binding.loop_fresh.retain(|fresh| fresh.regions > 0);
        }
        LoopExit {
            deferred_init_conflicts: join.conflicts,
            cleanup: join.cleanup,
            carried_moves,
            value_candidates,
        }
    }

    /// Deferred actions run by a `break` or `continue` edge.
    ///
    /// An unlabeled edge targets the innermost loop. A labeled edge targets the
    /// nearest active loop carrying that label. `None` fails closed when the
    /// source checker cannot identify the loop boundary.
    #[must_use]
    pub fn loop_edge_defers(&self, label: Option<&str>) -> Option<Vec<Arc<DeferredAction>>> {
        let region = self
            .regions
            .iter()
            .rev()
            .find(|region| region.is_loop_target(label))?;
        Some(
            self.deferred_scopes[region.floor..]
                .iter()
                .rev()
                .flat_map(|frame| frame.actions.iter().rev())
                .filter(|action| !action.failure_only)
                .cloned()
                .collect(),
        )
    }

    /// Open a deferred body. The body is checked once, from a state in which
    /// every visible binding holds its value, so what it records holds for
    /// any exit: [`Self::exit_defer_body`] returns its uses and effects.
    pub(crate) fn enter_defer_body(&mut self) {
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            binding.is_moved = false;
            binding.moved_at = None;
            binding.moved_places.clear();
            binding.lent_places.clear();
            binding.released_at = None;
        }
        self.regions.push(FlowRegion {
            floor: self.deferred_scopes.len(),
            entry: self.ownership_snapshot(),
            exposed_uses: Vec::new(),
            kind: RegionKind::Defer,
        });
    }

    /// Close the deferred body opened by [`Self::enter_defer_body`] and
    /// return what it does to the bindings outside it. The caller restores
    /// the ownership state the defer was registered in.
    ///
    /// # Panics
    ///
    /// Panics if the innermost flow region is not a deferred body, which
    /// indicates an unbalanced checker traversal.
    pub(crate) fn exit_defer_body(&mut self, failure_only: bool) -> DeferredAction {
        let region = self.regions.pop().expect("active deferred body");
        let RegionKind::Defer = region.kind else {
            panic!("innermost flow region is not a deferred body");
        };
        let depth = self.regions.len();
        let mut effects = Vec::new();
        for binding in self.scopes.iter().flat_map(IndexMap::values) {
            let Some(entry) = region.entry.get(binding.id) else {
                continue;
            };
            let effect = BindingEffect {
                reinit: binding
                    .loop_fresh
                    .iter()
                    .filter(|fresh| fresh.regions > depth)
                    .map(|fresh| fresh.path.clone())
                    .collect(),
                moved: binding.is_moved,
                moved_at: binding.moved_at.clone(),
                moved_places: binding.moved_places.clone(),
                released_at: binding.released_at.clone(),
                value_candidates: (binding.value_candidates != entry.value_candidates)
                    .then(|| binding.value_candidates.clone()),
                borrowed_value: (binding.borrowed_value != entry.borrowed_value)
                    .then_some(binding.borrowed_value),
            };
            if !effect.reinit.is_empty()
                || effect.moved
                || !effect.moved_places.is_empty()
                || effect.released_at.is_some()
                || effect.value_candidates.is_some()
                || effect.borrowed_value.is_some()
            {
                effects.push((binding.id, effect));
            }
        }
        DeferredAction {
            failure_only,
            uses: region.exposed_uses,
            effects,
        }
    }

    /// Run `actions`, in order, against the current ownership state: report
    /// each use the state cannot satisfy, then apply the action's effects.
    /// Enclosing flow regions note the uses as they would the body's own.
    ///
    /// A binding a same-scope redeclaration hid keeps the state it was hidden
    /// with; the actions run against a copy of it, since no later statement
    /// can change it and each exit starts from that state again.
    pub(crate) fn run_deferred_actions(
        &mut self,
        actions: &[Arc<DeferredAction>],
    ) -> Vec<DeferredConflict> {
        let mut hidden: IndexMap<TypeBindingId, (Ident, Binding)> = IndexMap::new();
        let mut conflicts = Vec::new();
        for action in actions {
            for exposed in &action.uses {
                self.note_use_by_id(exposed.binding, &exposed.path, &exposed.span, exposed.kind);
                self.note_deferred_lent_use(exposed);
                let Some((name, binding)) = self.action_binding(exposed.binding, &mut hidden)
                else {
                    continue;
                };
                if let Some(kind) = deferred_use_conflict(binding, exposed) {
                    conflicts.push(DeferredConflict {
                        binding: binding.id,
                        name,
                        ty: binding.ty.clone(),
                        span: exposed.span.clone(),
                        kind,
                    });
                }
            }
            let regions = self.regions.len();
            for (id, effect) in &action.effects {
                if let Some((_, binding)) = self.action_binding(*id, &mut hidden) {
                    apply_binding_effect(binding, effect, regions);
                }
            }
        }
        conflicts
    }

    fn note_deferred_lent_use(&mut self, exposed: &ExposedUse) {
        match exposed.kind {
            PlaceUse::Read { projection_base } => self.note_lent_read(
                exposed.binding,
                &exposed.path,
                &exposed.span,
                projection_base,
            ),
            PlaceUse::ActorInput(method) => {
                self.note_lent_input(exposed.binding, method, &exposed.span);
            }
            PlaceUse::Consume | PlaceUse::Release => {}
        }
    }

    /// Note a call of `method` that may read `owner` while an arm lends it.
    pub(crate) fn note_lent_input(
        &mut self,
        owner: TypeBindingId,
        method: crate::DefId,
        span: &Span,
    ) {
        let lent = self
            .binding_by_id(owner)
            .map(|binding| binding.lent_places.clone())
            .unwrap_or_default();
        for lent in lent {
            self.note_lent_use(owner, lent, span, LentUseKind::ActorInput(method));
        }
    }

    /// The binding an action names: visible, or hidden by a redeclaration in
    /// one of the scopes still open.
    fn action_binding<'a>(
        &'a mut self,
        id: TypeBindingId,
        hidden: &'a mut IndexMap<TypeBindingId, (Ident, Binding)>,
    ) -> Option<(Ident, &'a mut Binding)> {
        if let Some((name, binding)) = self
            .scopes
            .iter_mut()
            .flat_map(IndexMap::iter_mut)
            .find(|(_, binding)| binding.id == id)
        {
            return Some((*name, binding));
        }
        if !hidden.contains_key(&id) {
            let found = self
                .deferred_scopes
                .iter()
                .flat_map(|frame| frame.hidden.iter())
                .find(|(_, binding)| binding.id == id)?
                .clone();
            hidden.insert(id, found);
        }
        hidden.get_mut(&id).map(|(name, binding)| (*name, binding))
    }

    /// Bind `name` after every binding already in the current scope, so a
    /// same-scope redefinition sits at its own declaration's position for
    /// the scope-exit lints. A binding the redefinition hides stays reachable
    /// to the deferred actions registered while it was visible.
    fn bind(&mut self, name: Ident, binding: Binding) {
        let Some(scope) = self.scopes.last_mut() else {
            return;
        };
        if let Some(previous) = scope.shift_remove(&name) {
            if let Some(frame) = self.deferred_scopes.last_mut() {
                frame.shadowed.push((name, previous.clone()));
                if !frame.actions.is_empty() {
                    frame.hidden.push((name, previous));
                }
            }
        }
        scope.insert(name, binding);
    }

    /// Define a variable in the current scope (synthetic, no source span — not warned about).
    pub fn define(&mut self, name: hew_parser::ast::Ident, ty: Ty, is_mutable: bool) {
        let id = self.next_binding_id();
        self.bind(
            name,
            Binding {
                id,
                value_candidates: crate::check::IndirectCallCandidates::unknown(),
                ty,
                is_mutable,
                parameter_ownership: ParameterOwnership::Borrow,
                consume_implied: false,
                parameter_replacements: Vec::new(),
                borrowed_value: false,
                is_moved: false,
                init_state: InitState::Assigned,
                moved_at: None,
                moved_places: Vec::new(),
                lent_places: Vec::new(),
                consumed_at: None,
                released_at: None,
                loop_fresh: Vec::new(),
                read_count: 1, // synthetic bindings are always "used"
                observing_reads: 0,
                mutation: MutationState::Unwritten,
                capture_consumption: crate::ClosureCaptureConsumption::Retained,
                capture_take: None,
                declaration: None,
                def_span: None,
                shadow_span: None,
                origin: BindingOrigin::Synthetic,
                timed_select_arm: None,
            },
        );
    }

    /// Bind an actor state field that `init` must initialize. It is
    /// mutable, uninitialized on entry and exempt from the unused lint.
    pub fn define_deferred_field(&mut self, name: hew_parser::ast::Ident, ty: Ty) {
        self.define(name, ty, true);
        if let Some(binding) = self
            .scopes
            .last_mut()
            .and_then(|scope| scope.get_mut(&name))
        {
            binding.origin = BindingOrigin::DeferredField;
            binding.init_state = InitState::Unassigned;
        }
    }

    pub(crate) fn mark_unassigned(&mut self, name: hew_parser::ast::Ident) {
        if let Some(binding) = self
            .scopes
            .last_mut()
            .and_then(|scope| scope.get_mut(&name))
        {
            binding.init_state = InitState::Unassigned;
        }
    }

    pub(crate) fn unassigned(&self, name: hew_parser::ast::Ident) -> bool {
        self.lookup_ref(name)
            .is_some_and(|binding| binding.init_state == InitState::Unassigned)
    }

    pub(crate) fn first_store_allowed(&self, name: hew_parser::ast::Ident) -> bool {
        let Some((depth, _)) = self.lookup_ref_with_depth(name) else {
            return false;
        };
        self.initialization_floors
            .iter()
            .all(|floor| depth >= *floor)
            && self.regions.iter().all(|region| depth >= region.floor)
    }

    pub(crate) fn enter_initialization_boundary(&mut self) {
        self.initialization_floors.push(self.depth());
    }

    pub(crate) fn exit_initialization_boundary(&mut self) {
        self.initialization_floors
            .pop()
            .expect("initialization boundary is active");
    }

    pub(crate) fn initialization_conflicts(&self, ids: &[TypeBindingId]) -> Vec<(String, Binding)> {
        self.scopes
            .iter()
            .flat_map(IndexMap::iter)
            .filter(|(_, binding)| ids.contains(&binding.id))
            .map(|(name, binding)| (name.to_string(), binding.clone()))
            .collect()
    }

    /// Whether `name` is a deferred init field still awaiting its first store.
    #[must_use]
    pub fn deferred_field_uninitialized(&self, name: hew_parser::ast::Ident) -> bool {
        self.lookup_ref(name).is_some_and(|binding| {
            binding.deferred_init() && binding.init_state == InitState::Unassigned
        })
    }

    /// The binding id of `name` when it is a deferred init field.
    #[must_use]
    pub fn deferred_field_id(&self, name: hew_parser::ast::Ident) -> Option<TypeBindingId> {
        self.lookup_ref(name)
            .filter(|binding| binding.deferred_init())
            .map(|binding| binding.id)
    }

    /// Record exact declaration sites while the owning AST binding is in hand.
    pub fn set_binding_declaration(
        &mut self,
        name: hew_parser::ast::Ident,
        declaration: BindingDeclaration,
    ) {
        if let Some(binding) = self
            .scopes
            .iter_mut()
            .rev()
            .find_map(|scope| scope.get_mut(&name))
        {
            binding.declaration = Some(declaration);
        }
    }

    /// Define a user-visible variable with a source span for diagnostics.
    pub fn define_with_span(
        &mut self,
        name: hew_parser::ast::Ident,
        ty: Ty,
        is_mutable: bool,
        span: Span,
    ) {
        let id = self.next_binding_id();
        self.bind(
            name,
            Binding {
                id,
                value_candidates: crate::check::IndirectCallCandidates::unknown(),
                ty,
                is_mutable,
                parameter_ownership: ParameterOwnership::Borrow,
                consume_implied: false,
                parameter_replacements: Vec::new(),
                borrowed_value: false,
                is_moved: false,
                init_state: InitState::Assigned,
                moved_at: None,
                moved_places: Vec::new(),
                lent_places: Vec::new(),
                consumed_at: None,
                released_at: None,
                loop_fresh: Vec::new(),
                read_count: 0,
                observing_reads: 0,
                mutation: MutationState::Unwritten,
                capture_consumption: crate::ClosureCaptureConsumption::Retained,
                capture_take: None,
                declaration: None,
                def_span: Some(span.clone()),
                shadow_span: Some(span),
                origin: BindingOrigin::Local,
                timed_select_arm: None,
            },
        );
    }

    /// Define a user-visible function/method/init/hook **parameter** with a
    /// source span for outer-scope shadowing classification only.
    ///
    /// Deliberately keeps `def_span: None` (like the fully-synthetic
    /// `define`): parameters are exempt from the `UnusedVariable` /
    /// `NeverMutated` scope-exit lints, which key off `def_span`, matching
    /// existing behaviour before and after this constructor's introduction.
    /// Unlike `define`, `shadow_span` is populated so a nested local that
    /// shadows the parameter name is downgraded from hard error to warning,
    /// the same treatment given to shadowing a user-declared local variable.
    pub fn define_param_with_span(
        &mut self,
        name: hew_parser::ast::Ident,
        ty: Ty,
        is_mutable: bool,
        span: Span,
    ) {
        self.define_param_with_span_and_origin(
            name,
            ty,
            is_mutable,
            span,
            BindingOrigin::Parameter,
        );
    }

    /// Record that a parameter consumes because its handler owns the
    /// message, not because the source wrote `consume`.
    pub fn set_parameter_consume_implied(&mut self, name: hew_parser::ast::Ident) {
        if let Some(binding) = self
            .scopes
            .last_mut()
            .and_then(|scope| scope.get_mut(&name))
        {
            binding.parameter_ownership = ParameterOwnership::Consume;
            binding.consume_implied = true;
        }
    }

    /// Preserve declared parameter ownership independently of local mutability.
    pub fn set_parameter_consume(&mut self, name: hew_parser::ast::Ident, is_consume: bool) {
        if let Some(binding) = self
            .scopes
            .last_mut()
            .and_then(|scope| scope.get_mut(&name))
        {
            debug_assert!(binding.is_param());
            binding.parameter_ownership = ParameterOwnership::from_consume(is_consume);
        }
    }

    /// Define a method receiver parameter, preserving its caller-visible
    /// write-back provenance for mutation diagnostics.
    pub fn define_receiver_param_with_span(
        &mut self,
        name: hew_parser::ast::Ident,
        ty: Ty,
        is_mutable: bool,
        span: Span,
    ) {
        self.define_param_with_span_and_origin(
            name,
            ty,
            is_mutable,
            span,
            BindingOrigin::ReceiverParameter,
        );
    }

    fn define_param_with_span_and_origin(
        &mut self,
        name: hew_parser::ast::Ident,
        ty: Ty,
        is_mutable: bool,
        span: Span,
        origin: BindingOrigin,
    ) {
        let id = self.next_binding_id();
        self.bind(
            name,
            Binding {
                id,
                value_candidates: crate::check::IndirectCallCandidates::unknown(),
                ty,
                is_mutable,
                parameter_ownership: ParameterOwnership::Borrow,
                consume_implied: false,
                parameter_replacements: Vec::new(),
                borrowed_value: false,
                is_moved: false,
                init_state: InitState::Assigned,
                moved_at: None,
                moved_places: Vec::new(),
                lent_places: Vec::new(),
                consumed_at: None,
                released_at: None,
                loop_fresh: Vec::new(),
                read_count: 1, // exempt from unused-variable lint, like `define`
                observing_reads: 0,
                mutation: MutationState::Unwritten,
                capture_consumption: crate::ClosureCaptureConsumption::Retained,
                capture_take: None,
                declaration: None,
                def_span: None,
                shadow_span: Some(span),
                origin,
                timed_select_arm: None,
            },
        );
    }

    /// Check a closure against independent environment fields while retaining
    /// lexical binding identities for the checker-to-HIR capture contract.
    pub(crate) fn closure_environment(&self) -> Self {
        let mut environment = self.clone();
        environment.regions.clear();
        environment.enter_initialization_boundary();
        // A closure body may run after the enclosing deadline scope has ended.
        environment.deadline_scope_floors.clear();
        environment.mutation_root = None;
        environment.body_start = environment.next_binding_id;
        for frame in &mut environment.deferred_scopes {
            *frame = DeferFrame::default();
        }
        for binding in environment.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            // Captures are independent fields. Their access mode is inferred
            // from writes in this body, regardless of the enclosing binding's
            // mutability. A nested body starts its own observation window.
            binding.is_mutable = true;
            binding.mutation = MutationState::Unwritten;
            binding.capture_consumption = crate::ClosureCaptureConsumption::Retained;
            binding.capture_take = None;
            binding.consumed_at = None;
            binding.loop_fresh.clear();
        }
        environment
    }

    /// Preserve reads and fresh identities from a checked body without applying
    /// its private mutations or invocation-time moves to the enclosing scope.
    pub(crate) fn merge_closure_reads(&mut self, body: &Self) {
        self.next_binding_id = body.next_binding_id;
        // An enclosing arm decides the uses the body made of what it lends.
        self.lent_uses.clone_from(&body.lent_uses);
        self.refused_uses.clone_from(&body.refused_uses);
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            if let Some(checked) = body.binding_by_id(binding.id) {
                let captured = checked.read_count > binding.read_count;
                binding.read_count = binding.read_count.max(checked.read_count);
                // A closure that reads the binding observes whatever the
                // enclosing body wrote into it, whenever the closure runs.
                binding.observing_reads = binding.observing_reads.max(checked.observing_reads);
                if (captured || checked.mutation == MutationState::Observed)
                    && binding.mutation == MutationState::Unobserved
                {
                    binding.mutation = MutationState::Observed;
                }
            }
        }
    }

    /// The visible binding with identity `id`, with the name it is bound by.
    pub(crate) fn binding_name_by_id(&self, id: TypeBindingId) -> Option<(&Ident, &Binding)> {
        self.scopes
            .iter()
            .flat_map(IndexMap::iter)
            .find(|(_, binding)| binding.id == id)
    }

    pub(crate) fn binding_by_id(&self, id: TypeBindingId) -> Option<&Binding> {
        self.scopes
            .iter()
            .flat_map(IndexMap::values)
            .find(|binding| binding.id == id)
    }

    /// The name and type of the binding `id`.
    pub(crate) fn named_binding(&self, id: TypeBindingId) -> Option<(String, Ty)> {
        self.scopes
            .iter()
            .flatten()
            .find(|(_, binding)| binding.id == id)
            .map(|(name, binding)| (name.name.as_str().to_string(), binding.ty.clone()))
    }

    /// Record where a closure body takes `id`, keeping the first place.
    pub(crate) fn note_capture_take(&mut self, id: TypeBindingId, take: CaptureTakeSite) {
        if let Some(binding) = self.binding_by_id_mut(id) {
            binding.capture_take.get_or_insert(take);
        }
    }

    /// Mark a variable as moved, returning `true` if found.
    pub fn mark_moved(&mut self, name: hew_parser::ast::Ident, span: Span) -> bool {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.capture_consumption = crate::ClosureCaptureConsumption::Consumed;
                binding.is_moved = true;
                binding.consumed_at.get_or_insert_with(|| span.clone());
                binding.moved_at = Some(span);
                return true;
            }
        }
        false
    }

    /// Record that a closure body gives up the binding it captured.
    pub(crate) fn mark_capture_consumed(&mut self, id: TypeBindingId) {
        if let Some(binding) = self.binding_by_id_mut(id) {
            binding.capture_consumption = crate::ClosureCaptureConsumption::Consumed;
        }
    }

    /// Mark a binding as moved by its stable [`TypeBindingId`].
    pub(crate) fn mark_moved_by_id(&mut self, id: TypeBindingId, span: Span) {
        if let Some(binding) = self.binding_by_id_mut(id) {
            binding.capture_consumption = crate::ClosureCaptureConsumption::Consumed;
            binding.is_moved = true;
            binding.consumed_at.get_or_insert_with(|| span.clone());
            binding.moved_at = Some(span);
        }
    }

    /// Mark a place of the binding `id` moved: the whole for an empty path.
    pub(crate) fn move_by_id(&mut self, id: TypeBindingId, path: PlacePath, span: Span) {
        if path.is_empty() {
            self.mark_moved_by_id(id, span);
        } else if let Some(binding) = self.binding_by_id_mut(id) {
            move_binding_place(binding, path, span);
        }
    }

    fn binding_by_id_mut(&mut self, id: TypeBindingId) -> Option<&mut Binding> {
        self.scopes
            .iter_mut()
            .rev()
            .flat_map(IndexMap::values_mut)
            .find(|binding| binding.id == id)
    }

    /// The scope depth `id` was defined at.
    pub(crate) fn binding_depth(&self, id: TypeBindingId) -> Option<usize> {
        self.scopes
            .iter()
            .position(|scope| scope.values().any(|binding| binding.id == id))
    }

    /// Snapshot and reset per-body capture observation state on all currently
    /// visible bindings while checking an inline generator body.
    pub(crate) fn begin_capture_observation(
        &mut self,
    ) -> Vec<(
        TypeBindingId,
        MutationState,
        crate::ClosureCaptureConsumption,
    )> {
        let mut saved = Vec::new();
        for scope in &mut self.scopes {
            for binding in scope.values_mut() {
                saved.push((binding.id, binding.mutation, binding.capture_consumption));
                binding.mutation = MutationState::Unwritten;
                binding.capture_consumption = crate::ClosureCaptureConsumption::Retained;
            }
        }
        saved
    }

    /// Read observed capture `(access, consumption)` for `id`, and restore all
    /// outer observation states captured by [`Self::begin_capture_observation`].
    pub(crate) fn finish_capture_observation(
        &mut self,
        saved: Vec<(
            TypeBindingId,
            MutationState,
            crate::ClosureCaptureConsumption,
        )>,
    ) -> rustc_hash::FxHashMap<TypeBindingId, (MutationState, crate::ClosureCaptureConsumption)>
    {
        let rank = |state: MutationState| match state {
            MutationState::Unwritten => 0,
            MutationState::Unobserved => 1,
            MutationState::Observed => 2,
        };
        let mut observed =
            rustc_hash::FxHashMap::with_capacity_and_hasher(saved.len(), rustc_hash::FxBuildHasher);
        let saved_map: rustc_hash::FxHashMap<_, _> = saved
            .into_iter()
            .map(|(id, mutation, consumption)| (id, (mutation, consumption)))
            .collect();
        for scope in &mut self.scopes {
            for binding in scope.values_mut() {
                observed.insert(binding.id, (binding.mutation, binding.capture_consumption));
                if let Some(&(old_mutation, old_consumption)) = saved_map.get(&binding.id) {
                    if rank(old_mutation) > rank(binding.mutation) {
                        binding.mutation = old_mutation;
                    }
                    binding.capture_consumption = old_consumption;
                }
            }
        }
        observed
    }

    /// Record a strict sub-place of `name` as consumed, returning `true` if the
    /// binding was found.
    ///
    /// `path` must be non-empty; a whole-binding consume is [`Self::mark_moved`].
    /// Re-recording an already-consumed place keeps the FIRST consume site,
    /// which is the one a diagnostic should point at.
    pub fn mark_place_moved(
        &mut self,
        name: hew_parser::ast::Ident,
        path: PlacePath,
        span: Span,
    ) -> bool {
        debug_assert!(!path.is_empty(), "empty place path is `mark_moved`");
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                move_binding_place(binding, path, span);
                return true;
            }
        }
        false
    }

    /// The first already-consumed place of `name` that collides with a use of
    /// `path`, together with the colliding place and its consume site.
    ///
    /// The empty `path` asks the whole-value question: it collides with every
    /// consumed sub-place, because using a partially-moved aggregate by value
    /// would hand a second owner the storage that already moved out.
    #[must_use]
    pub fn place_move_conflict(
        &self,
        name: hew_parser::ast::Ident,
        path: &[String],
    ) -> Option<(PlaceConflict, PlacePath, Span)> {
        let binding = self.lookup_ref(name)?;
        binding.moved_places.iter().find_map(|moved| {
            let kind = place_conflict(&moved.path, path)?;
            Some((kind, moved.path.clone(), moved.moved_at.clone()))
        })
    }

    /// Record whether the initializer names a loan for binding flow.
    pub fn set_borrowed_value(&mut self, name: hew_parser::ast::Ident, loan: bool) {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.borrowed_value = loan;
                return;
            }
        }
    }

    /// Whether a selected place still carries an ordinary parameter borrow.
    #[must_use]
    pub fn place_borrows_parameter(&self, name: hew_parser::ast::Ident, path: &[String]) -> bool {
        self.lookup_ref(name).is_some_and(|binding| {
            binding.is_param()
                && !binding.is_receiver()
                && binding.parameter_ownership == ParameterOwnership::Borrow
                && !binding
                    .parameter_replacements
                    .iter()
                    .any(|replacement| path_extends(path, replacement))
        })
    }

    /// Plug the hole a consuming use left: re-initializing `name` at `path`
    /// gives that storage a fresh owner, discharging every consumed place at or
    /// under it.
    ///
    /// The empty `path` is a whole-binding re-initialization and additionally
    /// clears `is_moved`.
    pub fn reinit_place(&mut self, name: hew_parser::ast::Ident, path: &[String]) {
        let regions = self.regions.len();
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                reinit_binding(binding, path, regions);
                return;
            }
        }
    }

    /// Discharge one affine resource without making its closed handle bits
    /// unreadable. Returns the earlier discharge site when this binding was
    /// already released.
    pub fn mark_released(
        &mut self,
        name: hew_parser::ast::Ident,
        span: Span,
    ) -> Option<Option<Span>> {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.capture_consumption = crate::ClosureCaptureConsumption::Consumed;
                let prior = binding.released_at.clone();
                binding.released_at = Some(span);
                return Some(prior);
            }
        }
        None
    }

    /// Restore a binding after a validated receiver-identity method result is
    /// discarded in place. The method temporarily transfers the one owner
    /// through `consume self` and returns that exact owner to this binding.
    pub fn unmark_moved(&mut self, name: hew_parser::ast::Ident) -> bool {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.is_moved = false;
                binding.moved_at = None;
                return true;
            }
        }
        false
    }

    /// Capture the move/release state of every currently visible binding.
    ///
    /// Keyed by [`TypeBindingId`], so a shadowing re-`define` (which mints a
    /// fresh id) is never confused with the binding it shadows.
    #[must_use]
    pub fn ownership_snapshot(&self) -> OwnershipSnapshot {
        let mut states = IndexMap::new();
        for scope in &self.scopes {
            for binding in scope.values() {
                states.insert(
                    binding.id,
                    OwnershipState {
                        value_candidates: binding.value_candidates.clone(),
                        parameter_replacements: binding.parameter_replacements.clone(),
                        borrowed_value: binding.borrowed_value,
                        is_moved: binding.is_moved,
                        init_state: binding.init_state,
                        moved_at: binding.moved_at.clone(),
                        moved_places: binding.moved_places.clone(),
                        lent_places: binding.lent_places.clone(),
                        released_at: binding.released_at.clone(),
                        loop_fresh: binding.loop_fresh.clone(),
                    },
                );
            }
        }
        OwnershipSnapshot { states }
    }

    /// Reset every binding recorded in `snap` back to its snapshotted
    /// move/release state.
    ///
    /// Bindings created after the snapshot are absent from it and are left
    /// alone, as are lint accumulators on every binding.
    pub fn restore_ownership(&mut self, snap: &OwnershipSnapshot) {
        Self::apply_ownership(&mut self.scopes, &snap.states, &self.lent_arms);
    }

    /// Apply only the moves introduced by a selected pattern. Guards run
    /// before those transfers and may change unrelated ownership state, so
    /// restoring or joining the entire post-pattern snapshot would undo
    /// valid guard reinitializations.
    pub(crate) fn apply_pattern_moves(
        &mut self,
        before: &OwnershipSnapshot,
        selected: &OwnershipSnapshot,
    ) {
        for binding in self.scopes.iter_mut().flat_map(IndexMap::values_mut) {
            let (Some(before), Some(selected)) = (before.get(binding.id), selected.get(binding.id))
            else {
                continue;
            };
            if selected.is_moved && !before.is_moved {
                binding.is_moved = true;
                binding.moved_at.clone_from(&selected.moved_at);
            }
            for place in &selected.moved_places {
                if !before.moved_places.iter().any(|old| old.path == place.path)
                    && !binding
                        .moved_places
                        .iter()
                        .any(|old| old.path == place.path)
                {
                    binding.moved_places.push(place.clone());
                }
            }
            for lent in &selected.lent_places {
                if !before.lent_places.contains(lent) && !binding.lent_places.contains(lent) {
                    binding.lent_places.push(lent.clone());
                }
            }
        }
    }

    /// Join alternative execution paths: for every binding that existed at
    /// `entry`, take the union of its state across `exits`.
    ///
    /// Definite parameter replacements intersect across reaching exits.
    /// Union (may-analysis) is the sound direction for a consume: a value moved
    /// on any path is not usable after the join. Callers pass one exit snapshot
    /// per path that reaches the join — including the implicit fall-through
    /// path of an `if` without an `else`.
    ///
    /// Returns initialization conflicts and residual live-path cleanup.
    /// The unavailable-place union must not erase a reaching path's release.
    pub fn merge_ownership(
        &mut self,
        entry: &OwnershipSnapshot,
        exits: &[OwnershipSnapshot],
    ) -> OwnershipJoin {
        let settled: Vec<_> = exits
            .iter()
            .map(|exit| self.settled_snapshot(exit))
            .collect();
        let exits = settled.as_slice();
        let mut merged: IndexMap<TypeBindingId, OwnershipState> =
            IndexMap::with_capacity(entry.states.len());
        let mut conflicts = Vec::new();
        let mut cleanup = Vec::new();
        for (id, entry_state) in &entry.states {
            let mut reaching = exits.iter().filter_map(|exit| exit.states.get(id));
            // Entry identifies bindings, not an additional execution path.
            // Joining only reaching exits lets every arm repair a moved field.
            let mut state = reaching.next().unwrap_or(entry_state).clone();
            for exit_state in reaching {
                state
                    .value_candidates
                    .join(exit_state.value_candidates.clone());
                if exit_state.init_state != state.init_state {
                    conflicts.push(*id);
                    state.init_state = InitState::Unassigned;
                }
                state.parameter_replacements = common_parameter_replacements(
                    &state.parameter_replacements,
                    &exit_state.parameter_replacements,
                );
                state.borrowed_value |= exit_state.borrowed_value;
                if exit_state.is_moved && !state.is_moved {
                    state.is_moved = true;
                    state.moved_at.clone_from(&exit_state.moved_at);
                }
                if state.moved_at.is_none() {
                    state.moved_at.clone_from(&exit_state.moved_at);
                }
                // A place missing on any reaching path remains unavailable.
                for place in &exit_state.moved_places {
                    if !state.moved_places.iter().any(|m| m.path == place.path) {
                        state.moved_places.push(place.clone());
                    }
                }
                for lent in &exit_state.lent_places {
                    if !state.lent_places.contains(lent) {
                        state.lent_places.push(lent.clone());
                    }
                }
                if state.released_at.is_none() {
                    state.released_at.clone_from(&exit_state.released_at);
                }
                state.loop_fresh = common_fresh_places(&state.loop_fresh, &exit_state.loop_fresh);
            }
            if let Some(binding) = self.binding_by_id(*id) {
                for exit in exits.iter().filter_map(|exit| exit.get(*id)) {
                    let lost = state.is_moved
                        || state.released_at.is_some()
                        || state.init_state != exit.init_state
                        || state.moved_places.iter().any(|place| {
                            !exit.moved_places.iter().any(|old| old.path == place.path)
                        })
                        || exit
                            .parameter_replacements
                            .iter()
                            .any(|place| !state.parameter_replacements.contains(place));
                    if lost
                        && !exit.is_moved
                        && exit.released_at.is_none()
                        && exit.init_state == InitState::Assigned
                    {
                        let mut residual = binding.clone();
                        Self::apply_binding_ownership(&mut residual, exit, &self.lent_arms);
                        cleanup.push(residual);
                    }
                }
            }
            merged.insert(*id, state);
        }
        Self::apply_ownership(&mut self.scopes, &merged, &self.lent_arms);
        conflicts.sort_unstable_by_key(|id| id.0);
        conflicts.dedup();
        OwnershipJoin { conflicts, cleanup }
    }

    fn apply_ownership(
        scopes: &mut [IndexMap<Ident, Binding>],
        states: &IndexMap<TypeBindingId, OwnershipState>,
        arms: &LentArms,
    ) {
        for scope in scopes.iter_mut() {
            for binding in scope.values_mut() {
                if let Some(state) = states.get(&binding.id) {
                    Self::apply_binding_ownership(binding, state, arms);
                }
            }
        }
    }

    fn apply_binding_ownership(binding: &mut Binding, state: &OwnershipState, arms: &LentArms) {
        binding.value_candidates.clone_from(&state.value_candidates);
        binding
            .parameter_replacements
            .clone_from(&state.parameter_replacements);
        binding.borrowed_value = state.borrowed_value;
        binding.is_moved = state.is_moved;
        binding.init_state = state.init_state;
        binding.moved_at.clone_from(&state.moved_at);
        binding.moved_places.clone_from(&state.moved_places);
        binding.lent_places.clone_from(&state.lent_places);
        binding.released_at.clone_from(&state.released_at);
        binding.loop_fresh.clone_from(&state.loop_fresh);
        binding.move_state().settle(arms);
    }

    /// Mark a variable as written (reassigned after definition).
    ///
    /// The write starts a fresh observation window: whatever was read before
    /// it saw the old value, so `mutation_observed` resets here and only a
    /// later read can set it again. Value origins are updated separately at
    /// the checked assignment or mutable-call place.
    pub fn mark_written(&mut self, name: hew_parser::ast::Ident) {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.mutation = MutationState::Unobserved;
                return;
            }
        }
    }

    /// Enter the checking of a mutation of `name`, returning the previous
    /// mutation root to hand back to [`TypeEnv::end_mutation`].
    ///
    /// Reads taken inside this window resolve the target place or compute the
    /// new value from the old one; neither observes the mutation's result.
    pub fn begin_mutation(&mut self, name: hew_parser::ast::Ident) -> Option<TypeBindingId> {
        let previous = self.mutation_root;
        self.mutation_root = self.lookup_ref(name).map(|binding| binding.id);
        previous
    }

    /// Leave a mutation window opened by [`TypeEnv::begin_mutation`].
    pub fn end_mutation(&mut self, previous: Option<TypeBindingId>) {
        self.mutation_root = previous;
    }

    /// Discount the receiver read a mutating method call already took.
    ///
    /// `v.push(x)` resolves `v` as an ordinary read before the checker knows
    /// the method writes back, which is the same target resolution that plain
    /// assignment undoes with `unmark_used`. Skipped when the receiver is
    /// already the mutation root, since that read was never counted.
    pub fn discount_mutation_receiver_read(&mut self, name: hew_parser::ast::Ident) {
        let root = self.mutation_root;
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                if root != Some(binding.id) {
                    binding.observing_reads = binding.observing_reads.saturating_sub(1);
                }
                return;
            }
        }
    }

    /// Pop the current scope, returning diagnostics about unused/unmutated bindings.
    #[expect(
        clippy::missing_panics_doc,
        reason = "internal API, panics on invariant violation"
    )]
    pub fn pop_scope_with_warnings(&mut self) -> Vec<ScopeWarning> {
        let scope = self.scopes.pop().expect("cannot pop empty scope stack");
        let frame = self
            .deferred_scopes
            .pop()
            .expect("cannot pop empty defer-scope stack");
        self.settle_arms(&frame.arms);
        let mut warnings = Vec::new();
        for (name, binding) in &scope {
            if name.name.as_str().starts_with('_') {
                continue; // convention: _ prefix means intentionally unused
            }
            let Some(span) = &binding.def_span else {
                // A by-value `var` parameter has no `def_span` (it is exempt
                // from the unused / never-mutated lints), but a mutation of it
                // that nothing goes on to read is still a defect: the callee
                // owns the copy, so the write dies with the call frame. A
                // `consume` parameter took the caller's value outright, and a
                // receiver writes back, so neither is lost.
                if binding.origin == BindingOrigin::Parameter
                    && binding.is_mutable
                    && binding.parameter_ownership == ParameterOwnership::Borrow
                    && binding.mutation == MutationState::Unobserved
                {
                    if let Some(span) = &binding.shadow_span {
                        warnings.push(ScopeWarning {
                            name: name.name.to_string(),
                            span: span.clone(),
                            kind: ScopeWarningKind::VarParamMutationLost,
                            ty: binding.ty.clone(),
                            declaration: binding.declaration.clone(),
                        });
                    }
                }
                continue; // synthetic binding (self, params without spans, etc.)
            };
            if let (Some(arm), 1) = (&binding.timed_select_arm, binding.read_count) {
                warnings.push(ScopeWarning {
                    name: name.name.to_string(),
                    span: arm.clone(),
                    kind: ScopeWarningKind::TaskOutlivesTimedSelect,
                    ty: binding.ty.clone(),
                    declaration: binding.declaration.clone(),
                });
            }
            if binding.read_count == 0 {
                warnings.push(ScopeWarning {
                    name: name.name.to_string(),
                    span: span.clone(),
                    kind: ScopeWarningKind::Unused,
                    ty: binding.ty.clone(),
                    declaration: binding.declaration.clone(),
                });
            } else if binding.is_mutable && !binding.is_written() {
                warnings.push(ScopeWarning {
                    name: name.name.to_string(),
                    span: span.clone(),
                    kind: ScopeWarningKind::NeverMutated,
                    ty: binding.ty.clone(),
                    declaration: binding.declaration.clone(),
                });
            }
        }
        warnings
    }

    /// Open a `scope within` body: tasks defined inside it are cancelled
    /// when its deadline passes.
    pub fn enter_deadline_scope(&mut self) {
        self.deadline_scope_floors.push(self.scopes.len());
    }

    /// Close the innermost `scope within` body.
    ///
    /// # Panics
    ///
    /// Panics if no deadline scope is active, which indicates an unbalanced
    /// checker traversal.
    pub fn exit_deadline_scope(&mut self) {
        self.deadline_scope_floors
            .pop()
            .expect("cannot exit a deadline scope that was never entered");
    }

    /// Note that the task bound to `name` is the source `arm` of a `select`
    /// with an `after` timer. Only a first read counts, and only when the
    /// task was defined inside the innermost enclosing loop: a select that
    /// re-waits on an outer task each iteration joins it eventually. A task
    /// defined inside a `scope within` body is bounded by that deadline.
    pub fn note_timed_select_task(&mut self, name: hew_parser::ast::Ident, arm: &Span) {
        let floor = self
            .regions
            .iter()
            .rev()
            .find(|region| region.loop_frame().is_some())
            .map_or(0, |region| region.floor);
        let deadline = self.deadline_scope_floors.first().copied();
        let Some((depth, binding)) = self
            .scopes
            .iter_mut()
            .enumerate()
            .rev()
            .find_map(|(depth, scope)| scope.get_mut(&name).map(|binding| (depth, binding)))
        else {
            return;
        };
        if depth >= floor
            && deadline.is_none_or(|deadline| depth < deadline)
            && binding.read_count == 1
            && binding.def_span.is_some()
        {
            binding.timed_select_arm = Some(arm.clone());
        }
    }

    /// Look up a variable by name, marking it as used.
    #[must_use]
    pub fn lookup(&mut self, name: hew_parser::ast::Ident) -> Option<&Binding> {
        let root = self.mutation_root;
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.read_count += 1;
                Self::record_observing_read(binding, root);
                return Some(binding);
            }
        }
        None
    }

    /// Credit one read against the binding's mutation-observation state,
    /// unless the read belongs to a mutation of that same binding.
    fn record_observing_read(binding: &mut Binding, mutation_root: Option<TypeBindingId>) {
        if mutation_root == Some(binding.id) {
            return;
        }
        binding.observing_reads += 1;
        if binding.mutation == MutationState::Unobserved {
            binding.mutation = MutationState::Observed;
        }
    }

    /// Widen a binding's recorded type without marking it as used.
    ///
    /// Used when a reassignment joins an inferred closure binding to the
    /// callable shape that holds every closure assigned to it.
    pub fn widen_ty(&mut self, name: hew_parser::ast::Ident, ty: Ty) {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                binding.ty = ty;
                return;
            }
        }
    }

    /// Look up a variable by name without marking it as used.
    #[must_use]
    pub fn lookup_ref(&self, name: hew_parser::ast::Ident) -> Option<&Binding> {
        for scope in self.scopes.iter().rev() {
            if let Some(binding) = scope.get(&name) {
                return Some(binding);
            }
        }
        None
    }

    /// Retain the lexical places an already typed call may borrow or update
    /// once its receiver has selected a method.
    pub(crate) fn call_places(&self, names: impl IntoIterator<Item = Ident>) -> Self {
        let mut places = Self::new();
        places.next_binding_id = self.next_binding_id;
        for name in names {
            if let Some(binding) = self.lookup_ref(name) {
                places.scopes[0].insert(name, binding.clone());
            }
        }
        places
    }

    /// Read-only lookup with the defining lexical-scope index.
    ///
    /// Import bindings live in the persistent outer scope (index zero), while
    /// locals and parameters live in a body scope. Callers that validate an
    /// imported namespace must preserve that ordinary local-shadowing rule.
    #[must_use]
    pub fn lookup_ref_with_depth(&self, name: hew_parser::ast::Ident) -> Option<(usize, &Binding)> {
        self.scopes
            .iter()
            .enumerate()
            .rev()
            .find_map(|(depth, scope)| scope.get(&name).map(|binding| (depth, binding)))
    }

    /// Look up a variable by name, returning the scope depth where it was found. Marks as used.
    #[must_use]
    pub fn lookup_with_depth(&mut self, name: hew_parser::ast::Ident) -> Option<(usize, &Binding)> {
        self.lookup_binding_with_depth(name, None)
    }

    /// Look up an exact outer binding when a caller supplies its identity.
    /// Actor method inputs retain their field identity across lexical shadows.
    pub(crate) fn lookup_binding_with_depth(
        &mut self,
        name: hew_parser::ast::Ident,
        identity: Option<TypeBindingId>,
    ) -> Option<(usize, &Binding)> {
        let root = self.mutation_root;
        for (i, scope) in self.scopes.iter_mut().enumerate().rev() {
            if let Some(binding) = scope
                .get_mut(&name)
                .filter(|b| identity.is_none_or(|id| id == b.id))
            {
                binding.read_count += 1;
                Self::record_observing_read(binding, root);
                return Some((i, binding));
            }
        }
        None
    }

    /// Check if a variable is defined in the current (innermost) scope only.
    #[must_use]
    pub fn is_defined_in_current_scope(&self, name: hew_parser::ast::Ident) -> bool {
        self.scopes
            .last()
            .is_some_and(|scope| scope.contains_key(&name))
    }

    /// Get the depth of the scope stack.
    #[must_use]
    pub fn depth(&self) -> usize {
        self.scopes.len()
    }

    /// The bindings of scopes at `floor` and deeper, with their scope depth
    /// and name, whether or not they still hold their value on this path. A
    /// binding that a later one of the same name replaced is among them: its
    /// value stays until the scope ends.
    pub(crate) fn bindings_from(
        &self,
        floor: usize,
    ) -> impl Iterator<Item = (usize, &Ident, &Binding)> {
        self.scopes
            .iter()
            .zip(&self.deferred_scopes)
            .enumerate()
            .skip(floor)
            .flat_map(|(depth, (scope, frame))| {
                frame
                    .shadowed
                    .iter()
                    .map(|(name, binding)| (name, binding))
                    .chain(scope.iter())
                    .map(move |(name, binding)| (depth, name, binding))
            })
    }

    /// Check if `name` already exists in the current (innermost) scope.
    ///
    /// Returns `Some(Some(span))` when the binding has a shadow-classification
    /// span, `Some(None)` when found but synthetic, or `None` when the name
    /// is not bound in the current scope.
    #[must_use]
    pub fn find_in_current_scope(&self, name: hew_parser::ast::Ident) -> Option<Option<Span>> {
        self.scopes
            .last()
            .and_then(|scope| scope.get(&name))
            .map(|b| b.shadow_span.clone())
    }

    /// Check if a variable name exists in any outer scope (not the current one).
    ///
    /// Returns `Some(Some(span))` when the binding has a shadow-classification
    /// span, `Some(None)` when found but synthetic (e.g. actor fields), or
    /// `None` when the name is not bound in any outer scope.
    #[must_use]
    pub fn find_in_outer_scope(&self, name: hew_parser::ast::Ident) -> Option<Option<Span>> {
        // Skip the last (current) scope and check all outer scopes
        for scope in self.scopes.iter().rev().skip(1) {
            if let Some(binding) = scope.get(&name) {
                return Some(binding.shadow_span.clone());
            }
        }
        None
    }

    /// Return all variable names visible in the current scope stack.
    pub fn all_names(&self) -> impl Iterator<Item = Symbol> + '_ {
        self.scopes
            .iter()
            .rev()
            .flat_map(|scope| scope.keys().map(|key| key.name))
    }

    pub(crate) fn value_candidates(
        &self,
        id: TypeBindingId,
    ) -> Option<&crate::check::IndirectCallCandidates> {
        self.binding_by_id(id)
            .map(|binding| &binding.value_candidates)
    }

    pub(crate) fn set_value_candidates(
        &mut self,
        id: TypeBindingId,
        candidates: crate::check::IndirectCallCandidates,
    ) {
        if let Some(binding) = self
            .scopes
            .iter_mut()
            .flat_map(IndexMap::values_mut)
            .find(|binding| binding.id == id)
        {
            binding.value_candidates = candidates;
        }
    }

    pub(crate) fn visible_names(&self) -> impl Iterator<Item = (&Ident, &Binding)> {
        self.scopes.iter().flat_map(IndexMap::iter)
    }

    pub(crate) fn visible_bindings(&self) -> impl Iterator<Item = &Binding> {
        self.scopes.iter().flat_map(IndexMap::values)
    }

    pub(crate) fn visible_bindings_from_depth(
        &self,
        depth: usize,
    ) -> impl Iterator<Item = &Binding> {
        self.scopes.iter().skip(depth).flat_map(IndexMap::values)
    }

    /// Yield `(name, binding id)` for every binding in the innermost (current)
    /// scope only.
    ///
    /// The binding id is part of the pair so a shadowing re-`define` (which
    /// replaces the entry with a fresh id) is observable: comparing two
    /// snapshots by `(name, id)` distinguishes "same binding untouched" from
    /// "rebound in place". Used to compute the exact set of names a pattern
    /// branch introduced (see `bind_pattern`'s or-pattern arm).
    pub fn current_scope_bindings(&self) -> impl Iterator<Item = (Ident, TypeBindingId)> + '_ {
        self.scopes
            .last()
            .into_iter()
            .flat_map(|scope| scope.iter().map(|(name, b)| (*name, b.id)))
    }

    /// Undo the `is_used` mark on a variable (used for plain assignment LHS).
    /// Decrements the read count so that write-only variables are still detected.
    pub fn unmark_used(&mut self, name: hew_parser::ast::Ident) {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.get_mut(&name) {
                // Decrement the read count to undo the lookup that resolved the
                // assignment target. If the variable was genuinely read before
                // (read_count > 1), the count stays positive and the variable
                // remains "used". For write-only variables, count drops to 0.
                binding.read_count = binding.read_count.saturating_sub(1);
                return;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_define_and_lookup() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::I32, false);
        let binding = env.lookup(Ident::new("x")).unwrap();
        assert_eq!(binding.ty, Ty::I32);
        assert!(!binding.is_mutable);
    }

    #[test]
    fn test_shadowing() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::I32, false);
        env.push_scope();
        env.define(Ident::new("x"), Ty::Bool, true);

        let binding = env.lookup(Ident::new("x")).unwrap();
        assert_eq!(binding.ty, Ty::Bool);
        assert!(binding.is_mutable);

        env.pop_scope();
        let binding = env.lookup(Ident::new("x")).unwrap();
        assert_eq!(binding.ty, Ty::I32);
    }

    #[test]
    fn test_lookup_outer_scope() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::I32, false);
        env.push_scope();
        env.define(Ident::new("y"), Ty::Bool, false);

        // Can still find x from outer scope
        assert!(env.lookup(Ident::new("x")).is_some());
        assert!(env.lookup(Ident::new("y")).is_some());
    }

    #[test]
    fn test_undefined() {
        let mut env = TypeEnv::new();
        assert!(env.lookup(Ident::new("x")).is_none());
    }

    #[test]
    fn test_is_defined_in_current_scope() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::I32, false);
        env.push_scope();

        assert!(!env.is_defined_in_current_scope(Ident::new("x")));
        env.define(Ident::new("x"), Ty::Bool, false);
        assert!(env.is_defined_in_current_scope(Ident::new("x")));
    }

    #[test]
    fn test_mark_moved() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::String, false);
        assert!(!env.lookup(Ident::new("x")).unwrap().is_moved);

        assert!(env.mark_moved(Ident::new("x"), 10..20));
        let binding = env.lookup(Ident::new("x")).unwrap();
        assert!(binding.is_moved);
        assert_eq!(binding.moved_at, Some(10..20));
    }

    #[test]
    fn test_mark_moved_not_found() {
        let mut env = TypeEnv::new();
        assert!(!env.mark_moved(Ident::new("x"), 0..1));
    }

    #[test]
    fn test_new_binding_not_moved() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("x"), Ty::I32, false);
        let binding = env.lookup(Ident::new("x")).unwrap();
        assert!(!binding.is_moved);
        assert_eq!(binding.moved_at, None);
    }

    #[test]
    fn test_define_with_span_tracks_usage() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::I32, false, 0..5);
        // Not yet used
        let b = env.lookup_ref(Ident::new("x")).unwrap();
        assert_eq!(b.read_count, 0);
        assert!(!b.is_written());
        assert_eq!(b.def_span, Some(0..5));

        // lookup() marks as used
        let b = env.lookup(Ident::new("x")).unwrap();
        assert!(b.read_count > 0);
    }

    #[test]
    fn test_synthetic_define_always_used() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("self_"), Ty::I32, false);
        let b = env.lookup_ref(Ident::new("self_")).unwrap();
        assert!(b.read_count > 0, "synthetic bindings should start as used");
        assert!(b.def_span.is_none());
    }

    #[test]
    fn restore_ownership_undoes_a_move_taken_after_the_snapshot() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, false, 0..1);
        let entry = env.ownership_snapshot();

        assert!(env.mark_moved(Ident::new("x"), 10..20));
        assert!(env.mark_released(Ident::new("x"), 10..20).is_some());
        env.restore_ownership(&entry);

        let b = env.lookup_ref(Ident::new("x")).unwrap();
        assert!(!b.is_moved);
        assert_eq!(b.moved_at, None);
        assert_eq!(b.released_at, None);
    }

    #[test]
    fn restore_ownership_preserves_read_and_write_lint_state() {
        // R2: the snapshot carries ownership only. A read or a write inside a
        // branch arm must survive the restore, or the unused / never-mutated
        // lints regress silently.
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, true, 0..1);
        let entry = env.ownership_snapshot();

        let _ = env.lookup(Ident::new("x"));
        env.mark_written(Ident::new("x"));
        env.restore_ownership(&entry);

        let b = env.lookup_ref(Ident::new("x")).unwrap();
        assert_eq!(b.read_count, 1);
        assert!(b.is_written());
    }

    #[test]
    fn restore_ownership_leaves_bindings_created_after_the_snapshot_alone() {
        let mut env = TypeEnv::new();
        let entry = env.ownership_snapshot();
        env.define_with_span(Ident::new("later"), Ty::String, false, 0..1);
        assert!(env.mark_moved(Ident::new("later"), 5..6));

        env.restore_ownership(&entry);

        assert!(env.lookup_ref(Ident::new("later")).unwrap().is_moved);
    }

    #[test]
    fn restore_ownership_does_not_reach_a_shadowing_rebinding() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, false, 0..1);
        assert!(env.mark_moved(Ident::new("x"), 2..3));
        let entry = env.ownership_snapshot();

        env.push_scope();
        env.define_with_span(Ident::new("x"), Ty::String, false, 4..5);
        env.restore_ownership(&entry);

        // The inner `x` is a distinct binding id and keeps its own live state.
        assert!(!env.lookup_ref(Ident::new("x")).unwrap().is_moved);
        env.pop_scope();
        assert!(env.lookup_ref(Ident::new("x")).unwrap().is_moved);
    }

    #[test]
    fn parameter_replacements_join_selected_places_without_touching_siblings() {
        let mut env = TypeEnv::new();
        env.define_param_with_span(Ident::new("holder"), Ty::Unit, true, 0..1);
        let entry = env.ownership_snapshot();
        let parent = vec!["nested".to_string()];
        let child = vec!["nested".to_string(), "next".to_string()];
        let sibling = vec!["nested".to_string(), "other".to_string()];
        env.reinit_place(Ident::new("holder"), &parent);
        let parent_exit = env.ownership_snapshot();
        env.restore_ownership(&entry);
        env.reinit_place(Ident::new("holder"), &child);
        let child_exit = env.ownership_snapshot();
        env.merge_ownership(&entry, &[parent_exit, child_exit]);
        assert!(!env.place_borrows_parameter(Ident::new("holder"), &child));
        assert!(env.place_borrows_parameter(Ident::new("holder"), &sibling));
        assert!(env.place_borrows_parameter(Ident::new("holder"), &[]));
        let replaced = env.ownership_snapshot();
        env.merge_ownership(&entry, &[replaced, entry.clone()]);
        assert!(env.place_borrows_parameter(Ident::new("holder"), &child));
    }

    #[test]
    fn merge_ownership_unions_a_move_from_any_single_path() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, false, 0..1);
        let entry = env.ownership_snapshot();

        env.restore_ownership(&entry);
        let live_exit = env.ownership_snapshot();

        env.restore_ownership(&entry);
        assert!(env.mark_moved(Ident::new("x"), 10..20));
        let moved_exit = env.ownership_snapshot();

        env.merge_ownership(&entry, &[live_exit, moved_exit]);

        let b = env.lookup_ref(Ident::new("x")).unwrap();
        assert!(b.is_moved, "moved on one path means moved after the join");
        assert_eq!(b.moved_at, Some(10..20));
    }

    #[test]
    fn merge_ownership_unions_move_and_release_from_different_paths() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, false, 0..1);
        let entry = env.ownership_snapshot();

        env.restore_ownership(&entry);
        assert!(env.mark_moved(Ident::new("x"), 10..20));
        let moved_exit = env.ownership_snapshot();

        env.restore_ownership(&entry);
        assert!(env.mark_released(Ident::new("x"), 30..40).is_some());
        let released_exit = env.ownership_snapshot();

        env.merge_ownership(&entry, &[moved_exit, released_exit]);

        let b = env.lookup_ref(Ident::new("x")).unwrap();
        assert!(b.is_moved);
        assert_eq!(b.moved_at, Some(10..20));
        assert_eq!(b.released_at, Some(30..40));
    }

    #[test]
    fn merge_ownership_over_only_live_paths_leaves_the_binding_live() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::String, false, 0..1);
        let entry = env.ownership_snapshot();

        env.restore_ownership(&entry);
        assert!(env.mark_moved(Ident::new("x"), 10..20));
        let diverging_exit = env.ownership_snapshot();

        env.restore_ownership(&entry);
        let live_exit = env.ownership_snapshot();

        // The diverging arm's exit is excluded by the caller; it must not leak.
        env.merge_ownership(&entry, &[live_exit]);
        assert!(!env.lookup_ref(Ident::new("x")).unwrap().is_moved);

        // Including it flips the verdict, proving the exclusion is what matters.
        env.merge_ownership(&entry, &[diverging_exit]);
        assert!(env.lookup_ref(Ident::new("x")).unwrap().is_moved);
    }

    #[test]
    fn merge_ownership_ignores_bindings_that_did_not_exist_at_entry() {
        let mut env = TypeEnv::new();
        let entry = env.ownership_snapshot();
        env.define_with_span(Ident::new("arm_local"), Ty::String, false, 0..1);
        assert!(env.mark_moved(Ident::new("arm_local"), 5..6));
        let exit = env.ownership_snapshot();

        env.merge_ownership(&entry, &[exit]);

        assert!(env.lookup_ref(Ident::new("arm_local")).unwrap().is_moved);
    }

    #[test]
    fn test_mark_written() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        assert!(!env.lookup_ref(Ident::new("x")).unwrap().is_written());
        env.mark_written(Ident::new("x"));
        assert!(env.lookup_ref(Ident::new("x")).unwrap().is_written());
    }

    #[test]
    fn test_unmark_used_on_first_assignment() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        // Simulate what synthesize does during assignment target resolution
        let _ = env.lookup(Ident::new("x")); // read_count = 1
        assert!(env.lookup_ref(Ident::new("x")).unwrap().read_count > 0);
        // unmark_used should reverse it for first assignment
        env.unmark_used(Ident::new("x"));
        assert_eq!(env.lookup_ref(Ident::new("x")).unwrap().read_count, 0);
    }

    #[test]
    fn test_unmark_used_preserves_after_genuine_read() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        // First: variable is genuinely used somewhere
        let _ = env.lookup(Ident::new("x")); // read_count = 1
                                             // Then: an assignment target lookup + unmark (simulating `x = 1`)
        let _ = env.lookup(Ident::new("x")); // read_count = 2
        env.unmark_used(Ident::new("x")); // read_count = 1
        assert!(
            env.lookup_ref(Ident::new("x")).unwrap().read_count > 0,
            "unmark_used should not undo usage when there was a genuine read"
        );
    }

    #[test]
    fn test_lookup_ref_does_not_mark_used() {
        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("x"), Ty::I32, false, 0..5);
        let _ = env.lookup_ref(Ident::new("x"));
        assert_eq!(
            env.lookup_ref(Ident::new("x")).unwrap().read_count,
            0,
            "lookup_ref should not mark as used"
        );
    }

    #[test]
    fn test_pop_scope_warns_unused() {
        let mut env = TypeEnv::new();
        env.push_scope();
        env.define_with_span(Ident::new("unused"), Ty::I32, false, 0..6);
        let warnings = env.pop_scope_with_warnings();
        assert_eq!(warnings.len(), 1);
        assert_eq!(warnings[0].name, "unused");
        assert!(matches!(warnings[0].kind, ScopeWarningKind::Unused));
    }

    #[test]
    fn test_pop_scope_warns_never_mutated() {
        let mut env = TypeEnv::new();
        env.push_scope();
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        let _ = env.lookup(Ident::new("x")); // mark used but never written
        let warnings = env.pop_scope_with_warnings();
        assert_eq!(warnings.len(), 1);
        assert_eq!(warnings[0].name, "x");
        assert!(matches!(warnings[0].kind, ScopeWarningKind::NeverMutated));
    }

    #[test]
    fn test_pop_scope_no_warn_if_used_and_written() {
        let mut env = TypeEnv::new();
        env.push_scope();
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        let _ = env.lookup(Ident::new("x")); // used
        env.mark_written(Ident::new("x")); // written
        let warnings = env.pop_scope_with_warnings();
        assert!(warnings.is_empty(), "no warning for used+written var");
    }

    #[test]
    fn test_pop_scope_no_warn_underscore_prefix() {
        let mut env = TypeEnv::new();
        env.push_scope();
        env.define_with_span(Ident::new("_ignored"), Ty::I32, false, 0..8);
        let warnings = env.pop_scope_with_warnings();
        assert!(
            warnings.is_empty(),
            "_ prefix should suppress unused warning"
        );
    }

    #[test]
    fn test_pop_scope_no_warn_synthetic() {
        let mut env = TypeEnv::new();
        env.push_scope();
        // synthetic define — no span, read_count = 1
        env.define(Ident::new("self_"), Ty::I32, false);
        let warnings = env.pop_scope_with_warnings();
        assert!(
            warnings.is_empty(),
            "synthetic bindings should never produce warnings"
        );
    }

    #[test]
    fn test_pop_scope_unused_beats_never_mutated() {
        let mut env = TypeEnv::new();
        env.push_scope();
        // mutable AND unused — should get Unused, not NeverMutated
        env.define_with_span(Ident::new("x"), Ty::I32, true, 0..5);
        let warnings = env.pop_scope_with_warnings();
        assert_eq!(warnings.len(), 1);
        assert!(
            matches!(warnings[0].kind, ScopeWarningKind::Unused),
            "unused should take priority over never-mutated"
        );
    }

    #[test]
    fn test_all_names() {
        let mut env = TypeEnv::new();
        env.define(Ident::new("a"), Ty::I32, false);
        env.push_scope();
        env.define(Ident::new("b"), Ty::Bool, false);
        let names: Vec<_> = env.all_names().collect();
        assert!(names.contains(&Symbol::intern("a")));
        assert!(names.contains(&Symbol::intern("b")));
    }
}
