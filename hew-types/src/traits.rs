//! Trait definitions and automatic marker trait derivation.
//!
//! This module handles both built-in marker traits (Send, Copy, etc.)
//! and user-defined traits with methods.

use crate::ty::Ty;
use crate::BuiltinType;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use serde::{Deserialize, Serialize};
use std::collections::VecDeque;

/// Built-in marker traits that are automatically derived.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, strum::Display, strum::EnumIter,
)]
pub enum MarkerTrait {
    /// Can cross actor boundaries safely
    Send,
    /// Safe to share references across threads
    Sync,
    /// Implicitly copied on assignment
    Copy,
    /// Has `.clone()` method
    Clone,
    /// Equality comparable
    Eq,
    /// Numeric ordering comparable, including floating-point values.
    PartialOrd,
    /// Ordered
    Ord,
    /// Numeric value accepted by generic math builtins.
    Num,
    /// Hashable
    Hash,
    /// String formatting via `{}`
    Display,
    /// Debug formatting via `{:?}`
    Debug,
    /// Has destructor
    Drop,
    /// Can be deserialized from bytes
    Decode,
    /// Can be serialized to bytes
    Encode,
    /// Has a wire codec. The checker decides it from the checked `#[wire]`
    /// layouts (`check/serializable.rs`); the registry never admits it.
    Serializable,
    /// Owns an operating-system or runtime resource whose drop closes it.
    /// Applies to Duplex, Stream, Sink.
    Resource,
}

impl MarkerTrait {
    /// The compiler predicate this marker is, when a bound can name it.
    #[must_use]
    pub fn predicate(self) -> Option<crate::Predicate> {
        use crate::Predicate as P;
        Some(match self {
            Self::Send => P::Send,
            Self::Sync => P::Sync,
            Self::Copy => P::Copy,
            Self::Clone => P::Clone,
            Self::Eq => P::Eq,
            Self::PartialOrd => P::PartialOrd,
            Self::Ord => P::Ord,
            Self::Num => P::Num,
            Self::Hash => P::Hash,
            Self::Debug => P::Debug,
            Self::Decode => P::Decode,
            Self::Encode => P::Encode,
            Self::Serializable => P::Serializable,
            Self::Resource => P::Resource,
            Self::Display | Self::Drop => return None,
        })
    }

    /// The marker a compiler predicate decides.
    #[must_use]
    pub fn of_predicate(predicate: crate::Predicate) -> Self {
        use crate::Predicate as P;
        match predicate {
            P::Send => Self::Send,
            P::Sync => Self::Sync,
            P::Copy => Self::Copy,
            P::Clone => Self::Clone,
            P::Eq => Self::Eq,
            P::PartialOrd => Self::PartialOrd,
            P::Ord => Self::Ord,
            P::Num => Self::Num,
            P::Hash => Self::Hash,
            P::Debug => Self::Debug,
            P::Decode => Self::Decode,
            P::Encode => Self::Encode,
            P::Serializable => Self::Serializable,
            P::Resource => Self::Resource,
        }
    }

    /// Every marker trait, in declaration order.
    pub fn all() -> impl Iterator<Item = Self> {
        <Self as strum::IntoEnumIterator>::iter()
    }

    /// Parse a trait name string into the corresponding `MarkerTrait`, if it is one.
    #[must_use]
    pub fn from_name(name: &str) -> Option<Self> {
        Self::all().find(|marker| marker.to_string() == name)
    }
}

/// Registry of type definitions for trait checking.
///
/// This tracks type definitions and trait implementations to enable
/// automatic derivation of marker traits and method lookup.
#[derive(Debug, Clone, Default)]
pub struct TraitRegistry {
    /// The associated types each impl supplies and the binders of the
    /// projections still abstract. A member's own type can be a projection.
    pub(crate) associated_types: crate::check::AssociatedTypeSchemas,
    /// Struct/enum definitions: name → field types
    type_fields: HashMap<crate::TypeHead, Vec<Ty>>,
    /// Explicit negative impls: types that DO NOT implement a trait
    negative_impls: HashMap<crate::TypeHead, HashSet<MarkerTrait>>,
    /// Actor definitions (actors are always Send)
    actors: HashSet<crate::TypeHead>,
    /// Opaque handle types from loaded modules (e.g. "value.Value", "net.Connection").
    handle_types: HashSet<crate::TypeHead>,
    /// Foreign handles admitted only as owned actor construction inputs.
    pub(crate) user_handles: HashSet<crate::NominalId>,
    /// Drop types from loaded modules (e.g. "http.Request").
    drop_types: HashSet<crate::TypeHead>,
    /// Record types declared with the `record` keyword.
    ///
    /// Records are value types: marker derivation is entirely field-driven, and
    /// the `Resource` marker is always false regardless of field types (a record
    /// wrapping a resource field is not itself an OS/runtime resource).
    records: HashSet<crate::TypeHead>,
    /// Names of types declared with the `#[resource]` marker.
    ///
    /// A `#[resource]` type's inherent `close(self)` is BOTH the implicit-drop
    /// dispatch target AND a terminal consuming method: calling it
    /// moves the receiver, so a subsequent use is `UseAfterMove` and the
    /// scope-exit implicit drop is suppressed on the consumed path.
    ///
    /// This is the single source of truth for the user-declared `#[resource]`
    /// fact. The structural `MarkerTrait::Resource` derivation in
    /// `implements_marker` covers the built-in resource handles (`Duplex`,
    /// `CancellationToken`) on their type shape; this set covers the
    /// user/stdlib `#[resource]` declarations keyed by nominal identity. Both are owned by
    /// the registry so the checker keeps no parallel allowlist.
    resource_types: HashSet<crate::NominalId>,
    /// Names of types declared with the `#[linear]` marker. Single-owner, no
    /// implicit drop; tracked so the unused-binding lint can treat their handles
    /// as RAII (suppress) rather than nagging for an `_` prefix. See
    /// `register_linear_type` / `is_linear`.
    linear_types: HashSet<crate::NominalId>,
    /// Declared type-parameter names for generic user types.
    ///
    /// The declaration-owned binders used by each structural member set.
    type_params: HashMap<crate::TypeHead, Vec<crate::ParamHead>>,
    /// Unstarted captures and values resident or alive at a yield, indexed
    /// by the inferred generator's producer.
    pub(crate) generator_frame_types: HashMap<crate::ty::EffectBody, Vec<Ty>>,
    /// How many leading members of each frame are resident at a yield. The
    /// rest are only alive there, in scope or in an unfinished statement,
    /// and count for Send alone.
    pub(crate) generator_frame_residents: HashMap<crate::ty::EffectBody, usize>,
}

/// One interned `(type, marker)` question. Derivation state is indexed by
/// these ids, so recording that a member's answer feeds its container never
/// clones or hashes the container's type again: a tuple of n members would
/// otherwise cost n copies of the whole tuple.
type QueryId = usize;

struct MarkerQuery {
    ty: std::rc::Rc<Ty>,
    marker: MarkerTrait,
    proven: bool,
    queued: bool,
    parent: Option<QueryId>,
    users: HashSet<QueryId>,
}

struct MarkerDerivation<'a> {
    ids: HashMap<MarkerTrait, HashMap<std::rc::Rc<Ty>, QueryId>>,
    queries: Vec<MarkerQuery>,
    pending: VecDeque<QueryId>,
    current: Option<QueryId>,
    spawn: bool,
    type_param_bound: &'a dyn Fn(&Ty, MarkerTrait) -> bool,
}

fn marker_type_contains(ty: &Ty, needle: &Ty) -> bool {
    let mut pending = vec![ty];
    while let Some(ty) = pending.pop() {
        if ty == needle {
            return true;
        }
        ty.for_each_child(&mut |child| pending.push(child));
    }
    false
}

impl<'a> MarkerDerivation<'a> {
    fn new(type_param_bound: &'a dyn Fn(&Ty, MarkerTrait) -> bool) -> Self {
        Self {
            ids: HashMap::default(),
            queries: Vec::new(),
            pending: VecDeque::new(),
            current: None,
            spawn: false,
            type_param_bound,
        }
    }

    fn schedule(&mut self, id: QueryId) {
        if !self.queries[id].queued {
            self.queries[id].queued = true;
            self.pending.push_back(id);
        }
    }

    fn query(&mut self, ty: &Ty, marker: MarkerTrait) -> bool {
        let known = self.ids.get(&marker).and_then(|ids| ids.get(ty)).copied();
        let id = known.unwrap_or_else(|| {
            let id = self.queries.len();
            let key = std::rc::Rc::new(ty.clone());
            self.ids.entry(marker).or_default().insert(key.clone(), id);
            self.queries.push(MarkerQuery {
                ty: key,
                marker,
                proven: true,
                queued: false,
                parent: self.current,
                users: HashSet::default(),
            });
            id
        });
        if let Some(current) = self.current {
            self.queries[id].users.insert(current);
        }
        if known.is_some() {
            return self.queries[id].proven;
        }
        let mut ancestor = if matches!(ty, Ty::Named { head, args } if head.nominal().is_some() && !args.is_empty())
        {
            self.current
        } else {
            None
        };
        let mut growing = false;
        while let Some(previous) = ancestor {
            let previous_query = &self.queries[previous];
            if previous_query.marker == marker {
                if let (
                    Ty::Named {
                        head: old_head,
                        args: old,
                    },
                    Ty::Named { head, args },
                ) = (previous_query.ty.as_ref(), ty)
                {
                    if old_head == head
                        && old.len() == args.len()
                        && old != args
                        && old
                            .iter()
                            .zip(args)
                            .all(|(old, actual)| marker_type_contains(actual, old))
                    {
                        growing = true;
                        break;
                    }
                }
            }
            ancestor = previous_query.parent;
        }
        self.queries[id].proven = !growing;
        if !growing {
            self.schedule(id);
        }
        !growing
    }
}

impl TraitRegistry {
    /// Create a trait registry with the builtin marker constraints.
    #[must_use]
    pub fn new() -> Self {
        let mut registry = Self::default();
        registry.register_negative_impl(
            crate::KnownDecl::ActorTimerMailbox.head(),
            MarkerTrait::Send,
        );
        registry.register_negative_impl(
            crate::KnownDecl::ActorTimerMailbox.head(),
            MarkerTrait::Sync,
        );
        registry.register_negative_impl(crate::KnownDecl::Timer.head(), MarkerTrait::Send);
        registry.register_negative_impl(crate::KnownDecl::Timer.head(), MarkerTrait::Sync);
        registry
    }

    /// Register a type definition with its field types.
    pub fn register_type(&mut self, name: crate::TypeHead, field_types: Vec<Ty>) {
        self.type_fields.insert(name, field_types);
    }

    /// Whether this resolved type has registered structural members.
    #[must_use]
    pub fn has_type_markers(&self, name: crate::TypeHead) -> bool {
        self.type_fields.contains_key(&name)
    }

    /// The registered structural member types for `name`, if any.
    ///
    /// This is the same member set marker derivation walks. Ownership
    /// predicates that must see through an aggregate — an actor message
    /// argument whose record field is a `#[resource]` still transfers that
    /// resource — read it here rather than re-deriving field lists, so the two
    /// walks cannot disagree about what a type contains.
    #[must_use]
    pub fn member_types(&self, name: crate::TypeHead) -> Option<&[Ty]> {
        self.type_fields.get(&name).map(Vec::as_slice)
    }

    /// Register a `record` declaration so the marker-derivation path knows to
    /// suppress `Resource` and apply field-driven derivation exhaustively.
    ///
    /// Must be called in addition to `register_type` for every `record` decl.
    pub fn register_record_type(&mut self, name: crate::TypeHead) {
        self.records.insert(name);
    }

    /// Register an actor type.
    pub fn register_actor(&mut self, name: crate::TypeHead) {
        self.actors.insert(name);
    }

    /// Register an opaque handle type (e.g. "value.Value").
    pub fn register_handle_type(&mut self, name: crate::TypeHead) {
        self.handle_types.insert(name);
    }

    /// Register a drop type (e.g. "http.Request").
    pub fn register_drop_type(&mut self, name: crate::TypeHead) {
        self.drop_types.insert(name);
    }

    /// Check a canonical handle declaration identity.
    fn is_handle_type_any(&self, name: crate::TypeHead) -> bool {
        self.handle_types.contains(&name)
    }

    /// Check a canonical drop declaration identity.
    fn is_drop_type_any(&self, name: crate::TypeHead) -> bool {
        self.drop_types.contains(&name)
    }

    /// Ownership metadata attached to the selected declaration or compiler carrier.
    pub(crate) fn is_owned_handle(&self, head: crate::TypeHead) -> bool {
        self.handle_types.contains(&head) || self.drop_types.contains(&head)
    }

    /// Register a `#[resource]` type by its canonical declaration path.
    ///
    /// Called at type-decl registration for every user/stdlib `#[resource]`
    /// declaration. The registry is the single authority for this fact;
    /// `is_resource` is the only query path.
    pub fn register_resource_type(&mut self, name: crate::NominalId) {
        self.resource_types.insert(name);
    }

    /// Record `name` as a `#[linear]` type.
    ///
    /// Mirrors `register_resource_type`. A `#[linear]` type is single-owner with
    /// no implicit drop: leaving its handle unconsumed is already a hard
    /// `MustConsume` error, so the diagnostic layer treats it as a RAII handle and
    /// suppresses the redundant unused-binding warning. `is_linear` is the query.
    pub fn register_linear_type(&mut self, name: crate::NominalId) {
        self.linear_types.insert(name);
    }

    /// Register the binders belonging to the same declaration as its fields.
    /// Re-registration replaces both facts; unrelated declarations never share a row.
    pub fn register_type_params(&mut self, name: crate::TypeHead, params: Vec<crate::ParamHead>) {
        self.type_params.insert(name, params);
    }

    /// Report whether `name` is a `#[resource]` type.
    ///
    /// `resource_types` is keyed by nominal declaration identity. Missing
    /// metadata fails closed instead of retrying with a leaf spelling.
    #[must_use]
    pub fn is_resource(&self, name: crate::NominalId) -> bool {
        self.resource_types.contains(&name)
    }

    /// Return the canonical `#[resource]` declaration identities.
    ///
    /// Collection admission needs the complete set so it can reject a marker
    /// nested inside a value-type field walk, not only the outer key spelling.
    #[must_use]
    pub fn resource_type_ids(&self) -> &HashSet<crate::NominalId> {
        &self.resource_types
    }

    /// Report whether `name` is a canonical `#[linear]` declaration.
    #[must_use]
    pub fn is_linear(&self, name: crate::NominalId) -> bool {
        self.linear_types.contains(&name)
    }

    /// Return all registered `#[linear]` declaration identities.
    #[must_use]
    pub fn linear_type_ids(&self) -> &HashSet<crate::NominalId> {
        &self.linear_types
    }

    /// Register a negative impl (type does NOT implement trait).
    pub fn register_negative_impl(&mut self, type_name: crate::TypeHead, marker: MarkerTrait) {
        self.negative_impls
            .entry(type_name)
            .or_default()
            .insert(marker);
    }

    /// Check if a type implements a marker trait (automatic derivation).
    ///
    /// Marker traits are derived automatically based on the structure of the type:
    /// - Primitives implement most marker traits
    /// - Composite types implement a trait if all their components do
    /// - Actor handles are always `Send`
    /// - Negative impls can override automatic derivation
    #[must_use]
    pub fn implements_marker(&self, ty: &Ty, marker: MarkerTrait) -> bool {
        self.implements_marker_with_bounds(ty, marker, &|_, _| false)
    }

    /// Derive a marker using the caller's proven bounds on abstract parameters.
    /// The same structural walk checks concrete fields and nested arguments.
    #[must_use]
    pub(crate) fn implements_marker_with_bounds(
        &self,
        ty: &Ty,
        marker: MarkerTrait,
        type_param_bound: &dyn Fn(&Ty, MarkerTrait) -> bool,
    ) -> bool {
        self.derive_marker(ty, marker, &mut MarkerDerivation::new(type_param_bound))
    }

    pub(crate) fn spawn_transfer(&self, ty: &Ty, bound: &dyn Fn(&Ty, MarkerTrait) -> bool) -> bool {
        let mut visiting = MarkerDerivation::new(bound);
        visiting.spawn = true;
        self.derive_marker(ty, MarkerTrait::Send, &mut visiting)
    }

    /// An erased generator may be inside a record, closure or another frame.
    /// Follow only the members Send actually requires, never a callable's
    /// parameter types or a generator's yielded values.
    pub(crate) fn send_requires_written_generator(&self, ty: &Ty) -> bool {
        let mut proof = MarkerDerivation::new(&|_, _| false);
        !self.derive_marker(ty, MarkerTrait::Send, &mut proof)
            && proof.queries.iter().any(|query| {
                query.marker == MarkerTrait::Send
                    && !query.proven
                    && matches!(
                        query.ty.as_ref(),
                        Ty::Named {
                            head: crate::TypeHead::Builtin(BuiltinType::Generator),
                            ..
                        }
                    )
            })
    }

    fn derive_marker(
        &self,
        ty: &Ty,
        marker: MarkerTrait,
        visiting: &mut MarkerDerivation<'_>,
    ) -> bool {
        // The first question interned is the root.
        visiting.query(ty, marker);
        while let Some(id) = visiting.pending.pop_front() {
            visiting.queries[id].queued = false;
            if !visiting.queries[id].proven {
                continue;
            }
            visiting.current = Some(id);
            let ty = visiting.queries[id].ty.clone();
            let marker = visiting.queries[id].marker;
            if !self.evaluate_marker(&ty, marker, visiting) {
                visiting.queries[id].proven = false;
                for user in std::mem::take(&mut visiting.queries[id].users) {
                    visiting.schedule(user);
                }
            }
        }
        visiting.queries[0].proven
    }

    /// Coinductive marker facts start true and settle monotonically. Completed
    /// failures invalidate their users, including earlier provisional cycle
    /// answers; shared instantiated members are evaluated once unless a
    /// dependency changes. Growing polymorphic instances fail closed.
    #[expect(
        clippy::too_many_lines,
        reason = "marker derivation covers many Ty variants"
    )]
    fn evaluate_marker(
        &self,
        ty: &Ty,
        marker: MarkerTrait,
        visiting: &mut MarkerDerivation<'_>,
    ) -> bool {
        // An abstract leaf, a bare parameter or an associated projection,
        // has the marker its bounds in scope give it.
        if (matches!(ty, Ty::Named { head: crate::TypeHead::Param(_), args } if args.is_empty())
            || matches!(ty, Ty::AssocType { .. }))
            && (visiting.type_param_bound)(ty, marker)
        {
            return true;
        }
        // `Serializable` needs the checked wire layouts, which the checker
        // owns (`check/serializable.rs`); the registry never admits it.
        if marker == MarkerTrait::Serializable {
            return false;
        }
        if marker == MarkerTrait::Resource {
            // Only resource types are Resource; primitives are NOT.
            // Handled per-type below; fall through to the match.
        }
        if marker == MarkerTrait::Num {
            return ty.is_numeric();
        }
        match ty {
            Ty::GenericCallable { callable, .. } => visiting.query(callable, marker),
            // Primitives: always Send, Sync, Copy, Clone, Eq, Ord, Hash, Debug.
            // NOT Resource: primitives own no OS/runtime resource and need no drop close.
            // Isize/Usize are platform-sized integers: same marker set as fixed-width ints.
            // `instant` is a monotonic i64-nanos timestamp — ABI-identical to a
            // bare i64, so it carries the same marker set (without this an
            // `instant` actor field / spawn arg / message is rejected as
            // non-Send).
            Ty::I8
            | Ty::I16
            | Ty::I32
            | Ty::I64
            | Ty::IntLiteral { .. }
            | Ty::U8
            | Ty::U16
            | Ty::U32
            | Ty::U64
            | Ty::Isize
            | Ty::Usize
            | Ty::Bool
            | Ty::Char
            | Ty::Duration
            | Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Instant | BuiltinType::Timestamp),
                ..
            }
            | Ty::Unit
            | Ty::Error
            | Ty::Never => !matches!(marker, MarkerTrait::Resource),

            // Floats: most traits, including Eq and Hash, which use bitwise/total
            // semantics (the eq/hash thunks compare and hash the bit pattern, so
            // NaN==NaN when bits are identical and the relation is reflexive).
            // Still NOT Ord — float ordering stays IEEE partial (`PartialOrd`,
            // granted above via `is_numeric`); a total bitwise order is a
            // separate decision. NOT Resource (value type).
            Ty::F32 | Ty::F64 | Ty::FloatLiteral(_) => {
                !matches!(marker, MarkerTrait::Ord | MarkerTrait::Resource)
            }

            // String: Send + Sync + Clone + Encode + Decode, but NOT Copy
            Ty::String => matches!(
                marker,
                MarkerTrait::Send
                    | MarkerTrait::Sync
                    | MarkerTrait::Clone
                    | MarkerTrait::Eq
                    | MarkerTrait::Ord
                    | MarkerTrait::PartialOrd
                    | MarkerTrait::Hash
                    | MarkerTrait::Display
                    | MarkerTrait::Debug
                    | MarkerTrait::Encode
                    | MarkerTrait::Decode
            ),

            // Bytes: Send + Sync + Clone + Eq + Hash + Debug + Encode + Decode
            Ty::Bytes => matches!(
                marker,
                MarkerTrait::Send
                    | MarkerTrait::Sync
                    | MarkerTrait::Clone
                    | MarkerTrait::Eq
                    | MarkerTrait::Hash
                    | MarkerTrait::Debug
                    | MarkerTrait::Encode
                    | MarkerTrait::Decode
            ),

            // CancellationToken: ref-counted runtime handle. It is movable,
            // cloneable by retain, and dropped by release-ref; it is not Copy.
            Ty::CancellationToken => matches!(
                marker,
                MarkerTrait::Send
                    | MarkerTrait::Sync
                    | MarkerTrait::Clone
                    | MarkerTrait::Debug
                    | MarkerTrait::Resource
            ),

            // Sealed keys retain the original sendable arguments and move
            // once on retry. The keys have no copy or clone operation.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::StartKeys),
                ..
            } => matches!(
                marker,
                MarkerTrait::Send | MarkerTrait::Resource | MarkerTrait::Drop
            ),

            // Local actor and children set handles share an immutable identity.
            Ty::Named {
                head: crate::TypeHead::Actor(_) | crate::TypeHead::Builtin(BuiltinType::Children),
                ..
            } => matches!(
                marker,
                MarkerTrait::Send
                    | MarkerTrait::Sync
                    | MarkerTrait::Copy
                    | MarkerTrait::Clone
                    | MarkerTrait::Debug
            ),

            // Key-backed node identity values are immutable inline aggregates.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::NodeId | BuiltinType::Location),
                ..
            } => matches!(
                marker,
                MarkerTrait::Send
                    | MarkerTrait::Sync
                    | MarkerTrait::Copy
                    | MarkerTrait::Clone
                    | MarkerTrait::Eq
                    | MarkerTrait::Hash
                    | MarkerTrait::Display
                    | MarkerTrait::Debug
            ),

            // Ranges retain bounds and normalized sequence values by value.
            // Sharing or moving them retains the element's corresponding
            // marker obligation, including bounds on abstract element types.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Range),
                args,
            } if args.len() == 1 => match marker {
                MarkerTrait::Send | MarkerTrait::Sync | MarkerTrait::Copy | MarkerTrait::Clone => {
                    visiting.query(&args[0], marker)
                }
                _ => false,
            },

            // Stream<T> and Sink<T>: the two halves of one pipe. A half moves
            // between actors and its items cross that boundary, so Send/Sync
            // iff T: Send. Sink clones a producer handle; a Stream has one
            // consumer. Both are resources: release publishes EOF.
            Ty::Named {
                head: crate::TypeHead::Builtin(kind @ (BuiltinType::Stream | BuiltinType::Sink)),
                args,
                ..
            } if args.len() == 1 => match marker {
                MarkerTrait::Send | MarkerTrait::Sync => {
                    visiting.query(&args[0], MarkerTrait::Send)
                }
                MarkerTrait::Clone => *kind == BuiltinType::Sink,
                MarkerTrait::Resource | MarkerTrait::Debug => true,
                _ => false,
            },

            // actor(M) -> R: the user-visible lambda-actor handle.
            // Send/Sync iff BOTH M: Send AND R: Send (message and reply cross
            // the actor boundary).
            // NOT Clone: a lambda actor handle is not split or duplicated by
            //   cloning; `close(handle)` is how a program stops the actor.
            // Resource: yes — the handle carries the actor's lifecycle.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::ActorFn),
                args,
                ..
            } if args.len() == 2 => match marker {
                MarkerTrait::Send | MarkerTrait::Sync => {
                    visiting.query(&args[0], MarkerTrait::Send)
                        && visiting.query(&args[1], MarkerTrait::Send)
                }
                MarkerTrait::Resource => true,
                _ => false,
            },

            // Tuple: marker holds if ALL elements have it
            Ty::Tuple(elems) => elems.iter().all(|e| visiting.query(e, marker)),

            // Array: marker holds if element has it. A fixed array has no
            // `==` and no ordering; its elements are compared one by one.
            Ty::Array(inner, _) => {
                !matches!(
                    marker,
                    MarkerTrait::Eq | MarkerTrait::Ord | MarkerTrait::PartialOrd
                ) && visiting.query(inner, marker)
            }

            // Slice: like array but NOT Copy (unsized)
            Ty::Slice(elem) => {
                if marker == MarkerTrait::Copy {
                    false
                } else {
                    visiting.query(elem, marker)
                }
            }

            Ty::Named { head, args } => {
                let name = *head;
                let builtin = head.builtin();
                // Affine declarations are never bitwise-copyable, even when
                // their representation is a single pointer/integer or all of
                // their visible fields are Copy. Their declaration carries one
                // close/consume obligation that must move, not duplicate.
                if marker == MarkerTrait::Copy
                    && head
                        .nominal()
                        .is_some_and(|id| self.is_resource(id) || self.is_linear(id))
                {
                    return false;
                }
                if self.user_handle_denies(*head, marker) {
                    return visiting.spawn && marker == MarkerTrait::Send;
                }
                if let Some(negatives) = self.negative_impls.get(&name) {
                    if negatives.contains(&marker) {
                        return false;
                    }
                }
                // Canonical JSON/YAML values own managed serde trees. Reads borrow
                // the tree immutably; mutation preserves independent logical copies.
                // This contract supplies Send/Sync and automatic destruction,
                // independent of opaque handle rules.
                if builtin.is_some_and(BuiltinType::is_encoding_value) {
                    return matches!(
                        marker,
                        MarkerTrait::Send
                            | MarkerTrait::Sync
                            | MarkerTrait::Clone
                            | MarkerTrait::Drop
                    );
                }
                // Actors are always Send and Sync
                if self.actors.contains(&name)
                    && matches!(marker, MarkerTrait::Send | MarkerTrait::Sync)
                {
                    return true;
                }
                // Drop types (e.g. http.Request): Send + Clone + Debug but NOT Copy.
                // They own resources and need move semantics for actor sends.
                if self.is_drop_type_any(name) {
                    return matches!(
                        marker,
                        MarkerTrait::Send
                            | MarkerTrait::Sync
                            | MarkerTrait::Clone
                            | MarkerTrait::Debug
                            | MarkerTrait::Drop
                    );
                }
                // Opaque stdlib handle types: Send + Copy + Clone + Debug
                // (they're integer file descriptors or pointers at the ABI level)
                // Check both qualified ("net.Connection") and unqualified ("Connection") forms.
                if self.is_handle_type_any(name) {
                    return matches!(
                        marker,
                        MarkerTrait::Send
                            | MarkerTrait::Sync
                            | MarkerTrait::Copy
                            | MarkerTrait::Clone
                            | MarkerTrait::Debug
                    );
                }
                // Built-in generic collections: Send/Clone/Debug if elements are,
                // but NOT Copy (heap-allocated, mutable)
                if builtin.is_some_and(BuiltinType::is_collection) {
                    return match marker {
                        MarkerTrait::Copy | MarkerTrait::Ord | MarkerTrait::PartialOrd => false,
                        _ => args.iter().all(|a| visiting.query(a, marker)),
                    };
                }
                // Option<T> and Result<T,E>: pure value-type generic builtins.
                // All markers derive structurally from type arguments.
                // Resource uses ANY (not all): if any type argument is a built-in resource
                // handle (Duplex, ActorFn, CancellationToken), the wrapper MAY hold one and
                // must be treated as a resource too. Note: user `#[resource]` types (e.g.
                // `#[resource] type Conn { fd: i64 }`) return Resource=false from their own
                // structural field derivation (fields like i64 are not Resource), so
                // Option<user_resource> is correctly Resource=false here. Variant-aware close
                // for user-resource payloads inside Option/Result would need MIR/codegen
                // support.
                if matches!(builtin, Some(BuiltinType::Option | BuiltinType::Result)) {
                    return match marker {
                        MarkerTrait::Resource => args.iter().any(|a| visiting.query(a, marker)),
                        _ => args.iter().all(|a| visiting.query(a, marker)),
                    };
                }
                // Rc<T>/Weak<T>: reference-counted, single-threaded — explicitly
                // NOT Send or Sync. Both support Clone and Drop, but not Copy.
                if matches!(builtin, Some(BuiltinType::Rc | BuiltinType::Weak)) {
                    return matches!(marker, MarkerTrait::Clone | MarkerTrait::Drop);
                }
                // Record types: value types declared with `record`. Markers are
                // derived entirely from field types with two exceptions:
                //   - `Resource` is always false: a record wrapping a resource field
                //     is NOT itself an OS/runtime resource (no drop-close contract).
                // The two genuine exceptions (Resource, Num) are explicit; all
                // other markers share the structural `field_derives(marker)` rule
                // via the fallthrough.
                if self.records.contains(&name) {
                    match marker {
                        // Records are not OS/runtime resources or scalar numeric values.
                        MarkerTrait::Resource | MarkerTrait::Num => false,
                        _ => self.check_structural_fields(
                            name,
                            self.type_fields.get(&name).map_or(&[], Vec::as_slice),
                            args,
                            marker,
                            visiting,
                        ),
                    }
                } else if let Some(fields) = self.type_fields.get(&name) {
                    self.check_structural_fields(name, fields, args, marker, visiting)
                } else {
                    false // Unknown type — conservatively fail
                }
            }

            // Pointers: NOT Send (unless explicitly marked), but Copy
            Ty::Pointer { .. } => marker == MarkerTrait::Copy,

            // `&T` immutable borrow: Copy (a borrow is freely copyable) but NOT
            // Send — a borrow must not cross an actor boundary. Kept as a
            // distinct arm from the raw-pointer case above (not merged) so the
            // borrow marker policy can diverge in the send gate without
            // disturbing FFI-pointer semantics; today the result coincides.
            #[allow(
                clippy::match_same_arms,
                reason = "borrow send-policy is a deliberate seam for P5; do not merge with the raw-pointer arm"
            )]
            Ty::Borrow { .. } => marker == MarkerTrait::Copy,

            // An erased callable guarantees only its written capabilities.
            Ty::Function { capabilities, .. } => match marker {
                MarkerTrait::Clone => capabilities.clone,
                MarkerTrait::Send => capabilities.send,
                _ => false,
            },
            Ty::Closure {
                capabilities,
                captures,
                ..
            } => match marker {
                MarkerTrait::Send | MarkerTrait::Sync => captures
                    .iter()
                    .all(|capture| visiting.query(capture, marker)),
                MarkerTrait::Clone => {
                    capabilities.clone
                        && captures.iter().all(|capture| {
                            visiting.query(capture, MarkerTrait::Copy)
                                || visiting.query(capture, MarkerTrait::Clone)
                        })
                }
                _ => false,
            },

            // Var: NOT Send by default.
            // AssocType { base, .. }: a projection's marker disposition cannot
            // be decided without seeing the impl-side binding. The projection
            // is collapsed to a concrete `Ty` before reaching MIR; while still
            // unresolved (generic-fn signature), no marker query can be
            // meaningfully answered. Conservatively return `false` — callers
            // that need a marker on a projection must run projection-collapse
            // first.
            Ty::Var(_) | Ty::AssocType { .. } => false,
            // Yield and return operands leave the frame. Only the captured
            // state and values held across a yield travel with the generator.
            Ty::Generator { producers, .. } => {
                marker == MarkerTrait::Send
                    && !producers.is_empty()
                    && producers.iter().all(|producer| {
                        self.generator_frame(producer).is_some_and(|mut frame| {
                            frame.all(|(_, member)| visiting.query(&member, marker))
                        })
                    })
            }

            // Checker-expanded object bounds carry marker obligations directly,
            // by predicate identity; a declared trait spelled `Send` is not one.
            Ty::TraitObject { traits } => traits.iter().any(|bound| {
                marker.predicate().is_some_and(|predicate| {
                    bound.trait_id.and_then(crate::DefTable::as_predicate) == Some(predicate)
                })
            }),

            // Task<T> is a compiler-internal consume-once handle. It is NOT
            // Copy, Clone, or Eq. It IS Send iff T is Send (the task
            // executes on a thread; crossing the fork-block boundary is
            // structurally send-safe). For all other markers it is false today;
            // the full marker set for Task<T> is revisited when task handles
            // become user-accessible (v0.6+).
            Ty::Task(inner) => match marker {
                MarkerTrait::Send | MarkerTrait::Sync => visiting.query(inner, MarkerTrait::Send),
                _ => false,
            },
        }
    }

    /// The frame members resident at a yield, which decide the value class.
    pub(crate) fn resident_generator_frame(&self, body: &crate::ty::EffectBody) -> &[Ty] {
        let frame = self
            .generator_frame_types
            .get(body)
            .map_or(&[][..], Vec::as_slice);
        let residents = self
            .generator_frame_residents
            .get(body)
            .map_or(frame.len(), |residents| (*residents).min(frame.len()));
        &frame[..residents]
    }

    /// Pair each recorded frame member with its type at this construction.
    /// The marker query and its diagnostic must see the same substitution.
    pub(crate) fn generator_frame(
        &self,
        producer: &crate::ty::GeneratorProducer<Ty>,
    ) -> Option<impl Iterator<Item = (&Ty, Ty)>> {
        let frame = self.generator_frame_types.get(&producer.body)?;
        let substitutions = producer.arguments.iter().cloned().collect();
        Some(frame.iter().map(move |ty| {
            (
                ty,
                self.associated_types.instantiate_stored(ty, &substitutions),
            )
        }))
    }

    /// Check if a type is safe to send across actor boundaries.
    #[must_use]
    pub fn is_send(&self, ty: &Ty) -> bool {
        self.implements_marker(ty, MarkerTrait::Send)
    }

    fn user_handle_denies(&self, head: crate::TypeHead, marker: MarkerTrait) -> bool {
        head.nominal()
            .is_some_and(|id| self.user_handles.contains(&id))
            && matches!(
                marker,
                MarkerTrait::Copy | MarkerTrait::Clone | MarkerTrait::Send | MarkerTrait::Sync
            )
    }

    /// Explicit marker exclusions remain authoritative when a value carries
    /// more precise provenance than its erased type.
    #[must_use]
    pub fn denies_marker(&self, head: crate::TypeHead, marker: MarkerTrait) -> bool {
        self.user_handle_denies(head, marker)
            || self
                .negative_impls
                .get(&head)
                .is_some_and(|markers| markers.contains(&marker))
    }

    /// Check if a type is safe to share references across threads.
    #[must_use]
    pub fn is_sync(&self, ty: &Ty) -> bool {
        self.implements_marker(ty, MarkerTrait::Sync)
    }

    /// Substitute declaration-owned binders before proving member markers.
    fn check_structural_fields(
        &self,
        parent_name: crate::TypeHead,
        fields: &[Ty],
        args: &[Ty],
        marker: MarkerTrait,
        visiting: &mut MarkerDerivation<'_>,
    ) -> bool {
        let substitutions: HashMap<_, _> = self
            .type_params
            .get(&parent_name)
            .into_iter()
            .flatten()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        fields.iter().all(|field| {
            let field = self
                .associated_types
                .instantiate_stored(field, &substitutions);
            visiting.query(&field, marker)
        }) && args.iter().all(|arg| visiting.query(arg, marker))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ty::TraitObjectBound;

    fn vector(element: Ty) -> Ty {
        Ty::builtin_named(BuiltinType::Vec, vec![element])
    }

    #[test]
    fn a_wide_tuple_derives_its_markers_from_every_member() {
        // Each member records its container as a user by id, so a wide tuple
        // costs one copy of its type, not one per member.
        let width = 20_000;
        let mut members = vec![Ty::I64; width];
        let registry = TraitRegistry::new();
        assert!(registry.is_send(&Ty::Tuple(members.clone())));
        members[width - 1] = Ty::rc(Ty::I64);
        assert!(!registry.is_send(&Ty::Tuple(members)));
    }

    #[test]
    fn marker_shared_vector_member_dag_preserves_leaf_proofs() {
        for leaf in [Ty::I64, Ty::rc(Ty::I64)] {
            let mut registry = TraitRegistry::new();
            let base = Ty::user_for_test("MarkerDag0", vec![]);
            registry.register_type(base.head().unwrap(), vec![leaf.clone()]);
            let mut previous = base;
            for level in 1..=26 {
                let current = Ty::user_for_test(&format!("MarkerDag{level}"), vec![]);
                let child = vector(previous);
                registry.register_type(current.head().unwrap(), vec![child.clone(), child]);
                previous = current;
            }
            assert_eq!(registry.is_send(&previous), leaf == Ty::I64);
            assert_eq!(registry.is_sync(&previous), leaf == Ty::I64);
            assert!(registry.implements_marker(&previous, MarkerTrait::Clone));
        }
    }

    #[test]
    fn marker_recursive_members_do_not_cache_provisional_success() {
        let mut registry = TraitRegistry::new();
        let first = Ty::user_for_test("MarkerCycleFirst", vec![]);
        let second = Ty::user_for_test("MarkerCycleSecond", vec![]);
        registry.register_type(
            first.head().unwrap(),
            vec![vector(second.clone()), Ty::rc(Ty::I64)],
        );
        registry.register_type(second.head().unwrap(), vec![vector(first.clone())]);
        assert!(!registry.is_send(&Ty::Tuple(vec![second.clone(), first.clone()])));
        registry.register_type(first.head().unwrap(), vec![vector(second.clone()), Ty::I64]);
        assert!(registry.is_send(&first));
        assert!(registry.is_sync(&second));
    }

    #[test]
    fn marker_nested_generic_instances_preserve_substituted_members() {
        let mut registry = TraitRegistry::new();
        let head = Ty::user_for_test("MarkerHolder", vec![]).head().unwrap();
        let parameter = crate::ParamHead::for_test("MarkerT");
        registry.register_type_params(head, vec![parameter]);
        registry.register_type(head, vec![vector(Ty::param(parameter))]);
        let holder = |ty| Ty::named_head(head, vec![ty]);
        let safe = holder(holder(Ty::I64));
        let unsafe_value = holder(holder(Ty::rc(Ty::I64)));
        assert!(registry.is_send(&safe));
        assert!(!registry.is_send(&unsafe_value));
        assert!(!registry.is_sync(&Ty::Tuple(vec![safe, unsafe_value])));
    }

    #[test]
    fn marker_callable_clone_proof_uses_its_later_alternative() {
        let registry = TraitRegistry::new();
        let closure = Ty::Closure {
            capabilities: crate::CallableCapabilities {
                clone: true,
                ..crate::CallableCapabilities::default()
            },
            params: Vec::new(),
            ret: Box::new(Ty::I64),
            captures: vec![Ty::String],
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey::default()),
        };
        assert!(registry.implements_marker(&closure, MarkerTrait::Clone));
        assert!(!registry.implements_marker(&closure, MarkerTrait::Copy));
    }

    #[test]
    fn marker_growing_generic_members_terminate_without_granting_a_proof() {
        for stored in [false, true] {
            let mut registry = TraitRegistry::new();
            let head = Ty::user_for_test("MarkerGrow", vec![]).head().unwrap();
            let parameter = crate::ParamHead::for_test("GrowT");
            registry.register_type_params(head, vec![parameter]);
            let larger = Ty::Function {
                capabilities: crate::CallableCapabilities::default(),
                params: Vec::new(),
                ret: Box::new(Ty::param(parameter)),
            };
            let mut fields = vec![vector(Ty::named_head(head, vec![larger]))];
            if stored {
                fields.push(Ty::param(parameter));
            }
            registry.register_type(head, fields);
            assert!(!registry.is_send(&Ty::named_head(head, vec![Ty::I64])));
        }
    }

    #[test]
    fn marker_generic_callable_keeps_the_callers_parameter_bounds() {
        let registry = TraitRegistry::new();
        let parameter = crate::ParamHead::for_test("BoundT");
        let callable = Ty::GenericCallable {
            parameters: Vec::new(),
            callable: Box::new(Ty::Closure {
                capabilities: crate::CallableCapabilities::default(),
                params: Vec::new(),
                ret: Box::new(Ty::Unit),
                captures: vec![Ty::param(parameter)],
                identity: crate::ty::EffectBody::Closure(crate::check::SpanKey::default()),
            }),
        };
        assert!(registry.implements_marker_with_bounds(
            &callable,
            MarkerTrait::Send,
            &|leaf, marker| *leaf == Ty::param(parameter) && marker == MarkerTrait::Send
        ));
        assert!(!registry.is_send(&callable));
    }

    #[test]
    fn test_primitives_are_send() {
        let registry = TraitRegistry::new();
        assert!(registry.is_send(&Ty::I32));
        assert!(registry.is_send(&Ty::Bool));
        assert!(registry.is_send(&Ty::F64));
    }

    #[test]
    fn test_string_is_send() {
        let registry = TraitRegistry::new();
        assert!(registry.is_send(&Ty::String));
    }

    #[test]
    fn test_tuple_send_if_all_elements_send() {
        let registry = TraitRegistry::new();
        let tuple = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        assert!(registry.is_send(&tuple));
    }

    #[test]
    fn test_named_type_with_fields() {
        let mut registry = TraitRegistry::new();
        registry.register_type(
            crate::Ty::user_for_test("Point", vec![]).head().unwrap(),
            vec![Ty::I32, Ty::I32],
        );
        let point = Ty::named_for_test("Point", vec![]);
        assert!(registry.is_send(&point));
        assert!(registry.implements_marker(&point, MarkerTrait::Copy));
    }

    #[test]
    fn affine_declarations_are_not_copy_even_with_copy_fields() {
        let mut registry = TraitRegistry::new();
        for name in ["ResourceHandle", "LinearHandle"] {
            registry.register_type(
                Ty::user_for_test(name, vec![]).head().unwrap(),
                vec![Ty::I64],
            );
        }
        registry.register_resource_type(crate::NominalId::for_test("ResourceHandle"));
        registry.register_linear_type(crate::NominalId::for_test("LinearHandle"));

        for name in [
            "ResourceHandle",
            "module.ResourceHandle",
            "LinearHandle",
            "module.LinearHandle",
        ] {
            let ty = Ty::named_for_test(name, vec![]);
            assert!(
                !registry.implements_marker(&ty, MarkerTrait::Copy),
                "affine declaration `{name}` must move despite its scalar representation"
            );
        }
    }

    #[test]
    fn test_negative_impl() {
        let mut registry = TraitRegistry::new();
        registry.register_type(
            crate::Ty::user_for_test("Handle", vec![]).head().unwrap(),
            vec![Ty::I32],
        );
        registry.register_negative_impl(
            crate::Ty::user_for_test("Handle", vec![]).head().unwrap(),
            MarkerTrait::Send,
        );
        let handle = Ty::named_for_test("Handle", vec![]);
        assert!(!registry.is_send(&handle));
    }

    #[test]
    fn test_floats_eq_and_hash_but_not_ord() {
        // Floats satisfy Eq and Hash under bitwise/total semantics, but Ord
        // stays IEEE-partial (PartialOrd only).
        let registry = TraitRegistry::new();
        assert!(registry.implements_marker(&Ty::F64, MarkerTrait::Eq));
        assert!(registry.implements_marker(&Ty::F32, MarkerTrait::Hash));
        assert!(registry.implements_marker(&Ty::F64, MarkerTrait::PartialOrd));
        assert!(!registry.implements_marker(&Ty::F64, MarkerTrait::Ord));
    }

    #[test]
    fn test_option_derives_from_inner() {
        // The production path never registers Option via register_type, so a
        // plain TraitRegistry::new() exercises the real builtin arm; registering
        // "Option" here would mask a bug.
        let registry = TraitRegistry::new();
        let option_i32 = Ty::option(Ty::I32);
        assert!(registry.is_send(&option_i32));
        assert!(registry.implements_marker(&option_i32, MarkerTrait::Copy));
    }

    #[test]
    fn test_erased_function_does_not_guarantee_send() {
        let registry = TraitRegistry::new();
        let fn_ty = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Bool),
        };
        assert!(!registry.is_send(&fn_ty));
    }

    #[test]
    fn test_primitives_are_sync() {
        let registry = TraitRegistry::new();
        assert!(registry.is_sync(&Ty::I32));
        assert!(registry.is_sync(&Ty::Bool));
        assert!(registry.is_sync(&Ty::F64));
        assert!(registry.is_sync(&Ty::String));
    }

    #[test]
    fn test_struct_with_send_fields_is_sync() {
        let mut registry = TraitRegistry::new();
        registry.register_type(
            crate::Ty::user_for_test("Point", vec![]).head().unwrap(),
            vec![Ty::I32, Ty::I32],
        );
        let point = Ty::named_for_test("Point", vec![]);
        assert!(registry.is_sync(&point));
    }

    #[test]
    fn test_pointer_is_not_sync() {
        let registry = TraitRegistry::new();
        let ptr = Ty::Pointer {
            pointee: Box::new(Ty::I32),
            is_mutable: false,
        };
        assert!(!registry.is_sync(&ptr));
    }

    /// §4e: an immutable borrow `&T` is `Copy` but NOT `Send` — sending a
    /// borrow across an actor boundary must be rejected. The rejection flows
    /// through the dedicated `Ty::Borrow` marker arm (borrow-specific), so it
    /// is distinguishable from the accidental `*const T` pointer rejection.
    #[test]
    fn test_borrow_is_copy_not_send() {
        let registry = TraitRegistry::new();
        let borrow = Ty::Borrow {
            pointee: Box::new(Ty::String),
        };
        // Copy: a borrow is freely copyable (it is just a reference).
        assert!(registry.implements_marker(&borrow, MarkerTrait::Copy));
        // NOT Send: a borrow must not cross an actor boundary.
        assert!(!registry.is_send(&borrow));
        assert!(!registry.implements_marker(&borrow, MarkerTrait::Send));
    }

    #[test]
    fn test_vec_is_send_when_element_is_send() {
        let registry = TraitRegistry::new();
        let vec_i32 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            args: vec![Ty::I32],
        };
        assert!(registry.is_send(&vec_i32));
        assert!(registry.is_sync(&vec_i32));
        assert!(registry.implements_marker(&vec_i32, MarkerTrait::Clone));
        assert!(!registry.implements_marker(&vec_i32, MarkerTrait::Copy));
    }

    #[test]
    fn test_hashmap_is_send_when_elements_are_send() {
        let registry = TraitRegistry::new();
        let map = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::HashMap),
            args: vec![Ty::String, Ty::I32],
        };
        assert!(registry.is_send(&map));
        assert!(!registry.implements_marker(&map, MarkerTrait::Copy));
    }

    #[test]
    fn test_hashset_is_send_when_element_is_send() {
        let registry = TraitRegistry::new();
        let set = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::HashSet),
            args: vec![Ty::String],
        };
        assert!(registry.is_send(&set));
        assert!(registry.is_sync(&set));
        assert!(registry.implements_marker(&set, MarkerTrait::Clone));
        assert!(!registry.implements_marker(&set, MarkerTrait::Copy));
    }

    #[test]
    fn test_hashset_not_send_when_element_not_send() {
        let registry = TraitRegistry::new();
        let ptr = Ty::Pointer {
            pointee: Box::new(Ty::I32),
            is_mutable: false,
        };
        let set_ptr = Ty::named_for_test("HashSet", vec![ptr]);
        assert!(!registry.is_send(&set_ptr));
    }

    #[test]
    fn test_hashset_rc_element_is_not_send() {
        // Rc<T> is explicitly non-Send (single-threaded ref-count). HashSet<Rc<T>>
        // must remain non-Send even after the HashSet Send-marker fix, exercising
        // the element-propagation path with Rc rather than a raw pointer.
        let registry = TraitRegistry::new();
        let rc_i32 = Ty::named_for_test("Rc", vec![Ty::I32]);
        let set_rc = Ty::named_for_test("HashSet", vec![rc_i32]);
        assert!(!registry.is_send(&set_rc));
        assert!(!registry.is_sync(&set_rc));
    }

    #[test]
    fn range_value_markers_derive_from_the_element() {
        let registry = TraitRegistry::new();
        let range = |element| Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Range),
            args: vec![element],
        };
        for element in [Ty::I8, Ty::I64, Ty::U64] {
            for marker in [
                MarkerTrait::Send,
                MarkerTrait::Sync,
                MarkerTrait::Copy,
                MarkerTrait::Clone,
            ] {
                assert!(registry.implements_marker(&range(element.clone()), marker));
            }
        }
        let local = Ty::named_for_test("Rc", vec![Ty::I64]);
        assert!(!registry.is_send(&range(local.clone())));
        assert!(!registry.is_sync(&range(local.clone())));
        assert!(!registry.implements_marker(&range(local), MarkerTrait::Copy));
        let borrowed = Ty::Borrow {
            pointee: Box::new(Ty::I64),
        };
        assert!(!registry.is_send(&range(borrowed)));
        let parameter = crate::ParamHead::for_test("RangeElement");
        let abstract_range = range(Ty::param(parameter));
        for marker in [MarkerTrait::Send, MarkerTrait::Copy, MarkerTrait::Clone] {
            assert!(!registry.implements_marker(&abstract_range, marker));
            assert!(registry.implements_marker_with_bounds(
                &abstract_range,
                marker,
                &|leaf, required| *leaf == Ty::param(parameter) && required == marker
            ));
        }
    }

    #[test]
    fn range_send_does_not_make_affine_elements_copyable() {
        let registry = TraitRegistry::new();
        let range = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Range),
            args: vec![Ty::named_for_test("Stream", vec![Ty::I64])],
        };
        assert!(registry.is_send(&range));
        let authored_range = Ty::user_for_test("Range", vec![Ty::I64]);
        for marker in [MarkerTrait::Copy, MarkerTrait::Clone] {
            assert!(!registry.implements_marker(&range, marker));
            assert!(!registry.implements_marker(&authored_range, marker));
        }
        assert!(!registry.is_send(&authored_range));
    }

    #[test]
    fn marker_derivation_terminates_on_vec_indirected_recursive_enum() {
        // The marker derivation must be total on a recursive type graph
        // reachable through a collection: without the recursion guard, a
        // `Vec<Self>`-bearing enum overflows the stack. The enum is NOT Copy (heap-owning Vec field) but
        // the derivation must terminate to report that.
        let mut registry = TraitRegistry::new();
        let reply = Ty::named_for_test("RedisReply", vec![]);
        let vec_of_reply = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            args: vec![reply.clone()],
        };
        registry.register_type(
            crate::Ty::user_for_test("RedisReply", vec![])
                .head()
                .unwrap(),
            vec![vec_of_reply],
        );

        // Terminates (no overflow) and a Vec-bearing enum is not Copy.
        assert!(!registry.implements_marker(&reply, MarkerTrait::Copy));
    }

    #[test]
    fn test_closure_with_send_captures_is_send() {
        let registry = TraitRegistry::new();
        let closure = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Bool),
            captures: vec![Ty::I32, Ty::String],
        };
        assert!(registry.is_send(&closure));
        assert!(registry.is_sync(&closure));
    }

    #[test]
    fn test_closure_with_non_send_capture_is_not_send() {
        let registry = TraitRegistry::new();
        let ptr = Ty::Pointer {
            pointee: Box::new(Ty::I32),
            is_mutable: false,
        };
        let closure = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Bool),
            captures: vec![Ty::I32, ptr],
        };
        assert!(!registry.is_send(&closure));
    }

    #[test]
    fn test_closure_not_copy() {
        let registry = TraitRegistry::new();
        let closure = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::FUNCTION_ITEM,
            params: vec![],
            ret: Box::new(Ty::Unit),
            captures: vec![Ty::I32],
        };
        assert!(!registry.implements_marker(&closure, MarkerTrait::Copy));
        assert!(registry.implements_marker(&closure, MarkerTrait::Clone));
    }

    /// RI-01: the `TraitRegistry` is the single source of truth for the
    /// user-declared `#[resource]` fact. After the unify the checker keeps no
    /// parallel allowlist — a resource type is recognized ONLY because it was
    /// registered here, via the registry's own `is_resource` query.
    #[test]
    fn registry_is_sole_authority_for_resource_types() {
        let mut registry = TraitRegistry::new();
        // Unregistered type is not a resource.
        assert!(!registry.is_resource(crate::NominalId::for_test("Child")));

        registry.register_resource_type(crate::NominalId::for_test("Child"));
        // Registered bare name resolves through the registry alone.
        assert!(registry.is_resource(crate::NominalId::for_test("Child")));
        // A qualified declaration is a different nominal; no leaf retry is
        // permitted at the registry boundary.
        assert!(!registry.is_resource(crate::NominalId::for_test("process.Child")));
        // Nor is an unrelated qualified type admitted.
        assert!(!registry.is_resource(crate::NominalId::for_test("process.Parent")));
    }

    #[test]
    fn test_vec_not_send_when_element_not_send() {
        let registry = TraitRegistry::new();
        let ptr = Ty::Pointer {
            pointee: Box::new(Ty::I32),
            is_mutable: false,
        };
        let vec_ptr = Ty::named_for_test("Vec", vec![ptr]);
        assert!(!registry.is_send(&vec_ptr));
    }

    // =========================================================================
    // Stream/Sink: Send/Sync iff the element is Send; Sink alone is Clone
    // =========================================================================

    fn stream_of(elem: Ty) -> Ty {
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Stream),
            args: vec![elem],
        }
    }

    fn sink_of(elem: Ty) -> Ty {
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Sink),
            args: vec![elem],
        }
    }

    /// `Stream<T>`/`Sink<T>` are Send/Sync iff `T: Send` — a pipe handle
    /// crosses actor boundaries carrying its element type with it.
    #[test]
    fn stream_and_sink_are_send_sync_iff_element_is_send() {
        let registry = TraitRegistry::new();
        let stream_i64 = stream_of(Ty::I64);
        let sink_i64 = sink_of(Ty::I64);
        assert!(registry.is_send(&stream_i64), "Stream<i64> must be Send");
        assert!(registry.is_sync(&stream_i64), "Stream<i64> must be Sync");
        assert!(registry.is_send(&sink_i64), "Sink<i64> must be Send");
        assert!(registry.is_sync(&sink_i64), "Sink<i64> must be Sync");

        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        let stream_rc = stream_of(rc_i64.clone());
        let sink_rc = sink_of(rc_i64);
        assert!(
            !registry.is_send(&stream_rc),
            "Stream<Rc<i64>> must NOT be Send — Rc is not Send"
        );
        assert!(
            !registry.is_send(&sink_rc),
            "Sink<Rc<i64>> must NOT be Send — Rc is not Send"
        );
    }

    /// `Sink<T>` is Clone (adds a producer, EOF on the last one finishing);
    /// `Stream<T>` is not (one consumer).
    #[test]
    fn only_sink_is_clone() {
        let registry = TraitRegistry::new();
        assert!(registry.implements_marker(&sink_of(Ty::I64), MarkerTrait::Clone));
        assert!(!registry.implements_marker(&stream_of(Ty::I64), MarkerTrait::Clone));
    }

    /// Both handles are resources with a `Debug` impl; neither is Copy,
    /// Eq, Hash or Display.
    #[test]
    fn stream_and_sink_marker_inventory() {
        let registry = TraitRegistry::new();
        for handle in [stream_of(Ty::I64), sink_of(Ty::I64)] {
            assert!(registry.implements_marker(&handle, MarkerTrait::Resource));
            assert!(registry.implements_marker(&handle, MarkerTrait::Debug));
            assert!(!registry.implements_marker(&handle, MarkerTrait::Copy));
            assert!(!registry.implements_marker(&handle, MarkerTrait::Eq));
            assert!(!registry.implements_marker(&handle, MarkerTrait::Hash));
            assert!(!registry.implements_marker(&handle, MarkerTrait::Display));
        }
    }

    /// A user struct that holds a `Stream` field must NOT be Send when the
    /// element type is not Send — the not-Send-ness propagates structurally
    /// to its container. Load-bearing negative guard: sending a struct
    /// containing a pipe handle over non-Send elements to an actor is refused.
    #[test]
    fn struct_holding_stream_of_rc_is_not_send() {
        let mut registry = TraitRegistry::new();
        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        let stream_rc = stream_of(rc_i64);
        // type Worker { half: Stream<Rc<i64>>; id: i64 }
        registry.register_type(
            crate::Ty::user_for_test("Worker", vec![]).head().unwrap(),
            vec![stream_rc, Ty::I64],
        );
        let worker = Ty::named_for_test("Worker", vec![]);
        assert!(
            !registry.is_send(&worker),
            "Worker holding Stream<Rc<i64>> must NOT be Send"
        );
    }

    // =========================================================================
    // dyn Trait + Send resolves as Send (ghost-registry fix)
    // =========================================================================

    /// `dyn Trait + Send` carries an explicit Send bound: the marker derivation
    /// must recognize it and return true for Send.
    #[test]
    fn dyn_trait_plus_send_is_send() {
        let registry = TraitRegistry::new();
        let dyn_send = Ty::TraitObject {
            traits: vec![
                TraitObjectBound {
                    trait_name: "Handler".to_string(),
                    trait_id: None,
                    args: vec![],
                    assoc_bindings: vec![],
                },
                TraitObjectBound {
                    trait_name: "Send".to_string(),
                    trait_id: Some(crate::DefTable::predicate(crate::Predicate::Send)),
                    args: vec![],
                    assoc_bindings: vec![],
                },
            ],
        };
        assert!(
            registry.is_send(&dyn_send),
            "dyn Handler + Send must be Send"
        );
    }

    /// `dyn Trait` without `+ Send` must NOT be Send — the control case.
    #[test]
    fn dyn_trait_without_send_is_not_send() {
        let registry = TraitRegistry::new();
        let dyn_no_send = Ty::TraitObject {
            traits: vec![TraitObjectBound {
                trait_name: "Handler".to_string(),
                trait_id: None,
                args: vec![],
                assoc_bindings: vec![],
            }],
        };
        assert!(
            !registry.is_send(&dyn_no_send),
            "dyn Handler (no +Send) must NOT be Send"
        );
    }

    // =========================================================================
    // User-defined generic types derive Send from type args
    // =========================================================================

    /// Positive: `Box<T> { v: T }` with `T = i64` IS Send.
    /// Spec §4.1.2: "A type T satisfies Send if all its variant payload / field
    /// types satisfy Send." With T instantiated to i64 (which IS Send), Box<i64>
    /// must be Send.
    #[test]
    fn user_generic_struct_with_send_arg_is_send() {
        let mut registry = TraitRegistry::new();
        registry.register_type_params(
            Ty::user_for_test("Box", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );
        // Simulates: type Box<T> { v: T }
        // Registration stores the field as Ty::Named { name: "T" } — the type
        // parameter placeholder.
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("Box", vec![]).head().unwrap(),
            vec![t_param],
        );

        // Box<i64> — T instantiated to i64
        let box_i64 = Ty::named_for_test("Box", vec![Ty::I64]);
        assert!(
            registry.is_send(&box_i64),
            "Box<i64> must be Send (T = i64 is Send)"
        );
    }

    /// Positive: `enum Tree<T> { Leaf(T); Empty }` with `T = i64` IS Send.
    /// Variant payloads are stored as structural members alongside field types.
    #[test]
    fn user_generic_enum_with_send_arg_is_send() {
        let mut registry = TraitRegistry::new();
        registry.register_type_params(
            Ty::user_for_test("Tree", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );
        // Simulates: enum Tree<T> { Leaf(T); Empty }
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("Tree", vec![]).head().unwrap(),
            vec![t_param],
        );

        let tree_i64 = Ty::named_for_test("Tree", vec![Ty::I64]);
        assert!(
            registry.is_send(&tree_i64),
            "Tree<i64> must be Send (T = i64 is Send)"
        );
    }

    /// Positive: `Msg<T> { payload: T; id: i64 }` — struct with both a type-param
    /// field and a concrete field.  With T = i64 the whole struct IS Send.
    #[test]
    fn user_generic_struct_with_concrete_and_param_fields_is_send() {
        let mut registry = TraitRegistry::new();
        registry.register_type_params(
            Ty::user_for_test("Msg", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        // type Msg<T> { payload: T; id: i64 }
        registry.register_type(
            crate::Ty::user_for_test("Msg", vec![]).head().unwrap(),
            vec![t_param, Ty::I64],
        );

        let msg_i64 = Ty::named_for_test("Msg", vec![Ty::I64]);
        assert!(registry.is_send(&msg_i64), "Msg<i64> must be Send");
    }

    /// NEGATIVE GUARD — load-bearing fail-open prevention:
    /// `Box<T>` with `T = Rc<i64>` must NOT be Send.
    ///
    /// Rc<T> is NOT Send (single-threaded ref-count). Any container whose type
    /// argument is Rc must remain not-Send — admitting it would constitute an
    /// over-grant soundness hole (a Rc value crossing an actor boundary → data
    /// race).
    #[test]
    fn user_generic_struct_with_rc_arg_is_not_send() {
        let mut registry = TraitRegistry::new();
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("Box", vec![]).head().unwrap(),
            vec![t_param],
        );

        // Box<Rc<i64>> — Rc is explicitly not-Send
        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        let box_rc = Ty::named_for_test("Box", vec![rc_i64]);
        assert!(
            !registry.is_send(&box_rc),
            "Box<Rc<i64>> must NOT be Send — Rc is not Send"
        );
    }

    /// NEGATIVE GUARD: `Box<T>` with `T = Stream<Rc<i64>>` must NOT be Send.
    ///
    /// A pipe handle over a not-Send element is not-Send (see
    /// `stream_and_sink_are_send_sync_iff_element_is_send`). Wrapping it in a
    /// user generic container must not launder it into something sendable.
    #[test]
    fn user_generic_struct_with_stream_arg_is_not_send() {
        let mut registry = TraitRegistry::new();
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("Box", vec![]).head().unwrap(),
            vec![t_param],
        );

        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        let box_stream = Ty::named_for_test("Box", vec![stream_of(rc_i64)]);
        assert!(
            !registry.is_send(&box_stream),
            "Box<Stream<Rc<i64>>> must NOT be Send — the element is not Send"
        );
    }

    /// NEGATIVE GUARD: a concrete user struct that DIRECTLY holds a `Stream`
    /// field over a not-Send element (non-generic) must stay not-Send.
    #[test]
    fn concrete_struct_holding_stream_of_rc_is_not_send() {
        let mut registry = TraitRegistry::new();
        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        // type Holder { half: Stream<Rc<i64>>; value: i64 }
        registry.register_type(
            crate::Ty::user_for_test("Holder", vec![]).head().unwrap(),
            vec![stream_of(rc_i64), Ty::I64],
        );
        let holder = Ty::named_for_test("Holder", vec![]);
        assert!(
            !registry.is_send(&holder),
            "Holder (Stream<Rc<i64>> field) must NOT be Send"
        );
    }

    /// Regression guard: non-generic concrete structs whose fields are all Send
    /// must still be Send after the generic-derivation change.
    #[test]
    fn concrete_struct_with_all_send_fields_still_send_after_generic_fix() {
        let mut registry = TraitRegistry::new();
        registry.register_type(
            crate::Ty::user_for_test("Point", vec![]).head().unwrap(),
            vec![Ty::I64, Ty::I64],
        );
        let point = Ty::named_for_test("Point", vec![]);
        assert!(
            registry.is_send(&point),
            "Point (i64 fields) must remain Send"
        );
    }

    // =========================================================================
    // Regression for the placeholder over-grant soundness fix
    // =========================================================================

    /// Regression for the placeholder over-grant soundness hole:
    /// `type Wrapper<T> { hidden: NoSend; value: T }` — `NoSend` has an explicit
    /// negative Send fact via `register_negative_impl`.  `Wrapper<i64>` must NOT
    /// be Send even though the only type arg (`i64`) is Send.
    ///
    /// `NoSend` looks like a type-param placeholder (no builtin, no args, no
    /// `type_fields` entry); skipping it would let the args sweep see only
    /// `i64` and grant Send to the whole type, a soundness hole.
    #[test]
    fn negative_impl_field_not_laundered_by_generic_wrapper() {
        let mut registry = TraitRegistry::new();
        registry.register_type_params(
            Ty::user_for_test("PureWrapper", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        let no_send = Ty::named_for_test("NoSend", vec![]);
        // NoSend is a concrete type explicitly opted out of Send.
        registry.register_negative_impl(
            crate::Ty::user_for_test("NoSend", vec![]).head().unwrap(),
            MarkerTrait::Send,
        );
        // type Wrapper<T> { hidden: NoSend; value: T }
        registry.register_type(
            crate::Ty::user_for_test("Wrapper", vec![]).head().unwrap(),
            vec![no_send, t_param],
        );

        let wrapper_i64 = Ty::named_for_test("Wrapper", vec![Ty::I64]);
        assert!(
            !registry.is_send(&wrapper_i64),
            "Wrapper<i64> must NOT be Send: it holds a NoSend field (registered negative impl)"
        );
        // Positive control: a wrapper with a genuine param field only IS Send.
        let t_only = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("PureWrapper", vec![])
                .head()
                .unwrap(),
            vec![t_only],
        );
        let pure_i64 = Ty::named_for_test("PureWrapper", vec![Ty::I64]);
        assert!(
            registry.is_send(&pure_i64),
            "PureWrapper<i64> (no NoSend field) must remain Send"
        );
    }

    /// A generic type containing a concrete field with a negative marker fact
    /// for a marker OTHER than Send must also fail that specific marker while
    /// remaining Send-able (the negative fact is marker-scoped, not global).
    #[test]
    fn negative_impl_is_marker_scoped_not_global() {
        let mut registry = TraitRegistry::new();
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        let bad_sync = Ty::named_for_test("BadSync", vec![]);
        // BadSync has a negative Sync fact but NOT a negative Send fact.
        registry.register_negative_impl(
            crate::Ty::user_for_test("BadSync", vec![]).head().unwrap(),
            MarkerTrait::Sync,
        );
        // type Container<T> { bad: BadSync; item: T }
        registry.register_type(
            crate::Ty::user_for_test("Container", vec![])
                .head()
                .unwrap(),
            vec![bad_sync, t_param],
        );

        let container_i64 = Ty::named_for_test("Container", vec![Ty::I64]);
        // Must fail Sync (BadSync has negative Sync fact, must not be skipped).
        assert!(
            !registry.implements_marker(&container_i64, MarkerTrait::Sync),
            "Container<i64> must NOT be Sync: BadSync field has negative Sync fact"
        );
    }

    // =========================================================================
    // register_type_params: authoritative placeholder detection
    // =========================================================================

    /// POSITIVE: `Envelope<T> { id: i64; payload: T }` with `T = String` IS Send.
    ///
    /// Uses `register_type_params` so the placeholder check takes the
    /// authoritative path (declared-param list) rather than the heuristic.
    /// The concrete field `i64` must be checked directly; the type-param field
    /// `T` is deferred to the args sweep which checks `String` → Send.
    #[test]
    fn register_type_params_positive_all_send_fields() {
        let mut registry = TraitRegistry::new();
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        // type Envelope<T> { id: i64; payload: T }
        registry.register_type(
            crate::Ty::user_for_test("Envelope", vec![]).head().unwrap(),
            vec![Ty::I64, t_param],
        );
        registry.register_type_params(
            crate::Ty::user_for_test("Envelope", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );

        let env_string = Ty::named_for_test("Envelope", vec![Ty::String]);
        assert!(
            registry.is_send(&env_string),
            "Envelope<String> must be Send: i64 and String are both Send"
        );
    }

    /// NEGATIVE GUARD: `Envelope<T> { id: i64; payload: T }` with `T = Rc<i64>`
    /// must NOT be Send.
    ///
    /// With `register_type_params` registered, the placeholder check uses the
    /// authoritative param list. `T` is a placeholder (deferred to args sweep);
    /// the args sweep checks `Rc<i64>` → NOT Send → whole type is NOT Send.
    #[test]
    fn register_type_params_negative_non_send_arg() {
        let mut registry = TraitRegistry::new();
        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        registry.register_type(
            crate::Ty::user_for_test("Envelope", vec![]).head().unwrap(),
            vec![Ty::I64, t_param],
        );
        registry.register_type_params(
            crate::Ty::user_for_test("Envelope", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );

        let rc_i64 = Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Rc),
            args: vec![Ty::I64],
        };
        let env_rc = Ty::named_for_test("Envelope", vec![rc_i64]);
        assert!(
            !registry.is_send(&env_rc),
            "Envelope<Rc<i64>> must NOT be Send: Rc is not Send"
        );
    }

    /// NEGATIVE GUARD (fail-closed): with `register_type_params`, a concrete
    /// field whose name is NOT in the declared param list must be checked
    /// directly, NOT skipped as a placeholder.
    ///
    /// Setup:
    ///   - `ConcreteBad` is a REAL type registered with a non-Send field (`Rc<i64>`).
    ///   - `Wrapper<T>` has `ConcreteBad` as a field alongside type param `T`.
    ///   - `ConcreteBad` does NOT appear in the declared param list for `Wrapper`.
    ///
    /// Without `register_type_params`, `ConcreteBad` would pass the heuristic
    /// placeholder check (no `type_fields` entry at the time of check — if e.g.
    /// registration order is reversed) and be skipped. With the authoritative
    /// param list, `ConcreteBad` is correctly identified as concrete and checked
    /// directly, firing the non-Send derivation.
    #[test]
    fn register_type_params_concrete_field_not_skipped_as_placeholder() {
        let mut registry = TraitRegistry::new();

        // ConcreteBad has a Rc<i64> field — NOT Send.
        registry.register_type(
            crate::Ty::user_for_test("ConcreteBad", vec![])
                .head()
                .unwrap(),
            vec![Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Rc),
                args: vec![Ty::I64],
            }],
        );

        let t_param = Ty::param(crate::ParamHead::for_test("T"));
        let concrete_bad = Ty::named_for_test("ConcreteBad", vec![]);
        // type Wrapper<T> { bad: ConcreteBad; item: T }
        registry.register_type(
            crate::Ty::user_for_test("Wrapper", vec![]).head().unwrap(),
            vec![concrete_bad, t_param],
        );
        // Declare T as the only type parameter; ConcreteBad is NOT a param.
        registry.register_type_params(
            crate::Ty::user_for_test("Wrapper", vec![]).head().unwrap(),
            vec![crate::ParamHead::for_test("T")],
        );

        let wrapper_i64 = Ty::named_for_test("Wrapper", vec![Ty::I64]);
        assert!(
            !registry.is_send(&wrapper_i64),
            "Wrapper<i64> must NOT be Send: ConcreteBad field holds Rc<i64> (not Send)"
        );
    }

    // =========================================================================
    // Cross-module name-collision regression (lockstep write policy)
    // =========================================================================

    #[test]
    fn same_spelling_declarations_keep_distinct_marker_fields() {
        let first = crate::NominalId::for_test("first.Collision");
        let second = crate::NominalId::for_test("second.Collision");
        let head = |id, spelling| crate::TypeHead::Nominal(crate::NominalHead::new(id, spelling));
        let mut registry = TraitRegistry::new();
        registry.register_type(head(first, "Collision"), vec![Ty::I64]);
        registry.register_type(head(second, "Collision"), vec![Ty::rc(Ty::I64)]);
        assert!(registry.is_send(&Ty::named_head(head(first, "Collision"), vec![])));
        assert!(!registry.is_send(&Ty::named_head(head(second, "Collision"), vec![])));
        assert!(registry.is_send(&Ty::named_head(head(first, "renamed.alias"), vec![])));
    }
}
