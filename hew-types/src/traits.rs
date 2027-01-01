//! Trait definitions and automatic marker trait derivation.
//!
//! This module handles both built-in marker traits (Send, Copy, etc.)
//! and user-defined traits with methods.

use crate::capability_walk::outgrows;
use crate::ty::Ty;
use crate::BuiltinType;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use serde::{Deserialize, Serialize};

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
    pending: Vec<QueryId>,
    current: Option<QueryId>,
    spawn: bool,
    registry: &'a TraitRegistry,
    /// A growing instance was refused. The rest of its graph may have no end.
    endless: bool,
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
    fn new(
        registry: &'a TraitRegistry,
        type_param_bound: &'a dyn Fn(&Ty, MarkerTrait) -> bool,
    ) -> Self {
        Self {
            ids: HashMap::default(),
            queries: Vec::new(),
            pending: Vec::new(),
            current: None,
            spawn: false,
            registry,
            endless: false,
            type_param_bound,
        }
    }

    fn schedule(&mut self, id: QueryId) {
        if !self.queries[id].queued {
            self.queries[id].queued = true;
            self.pending.push(id);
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
        let mut around = Vec::new();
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
                    if old_head == head {
                        around.push(previous_query.ty.size());
                    }
                    if old_head == head
                        && old.len() == args.len()
                        && old != args
                        && old
                            .iter()
                            .zip(args)
                            .all(|(old, actual)| marker_type_contains(actual, old))
                        && self.registry.instantiation_grows(*head)
                    {
                        growing = true;
                        break;
                    }
                }
            }
            ancestor = previous_query.parent;
        }
        growing |= !around.is_empty() && outgrows(ty.size(), around.into_iter());
        self.endless |= growing;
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
        self.derive_marker(
            ty,
            marker,
            &mut MarkerDerivation::new(self, type_param_bound),
        )
    }

    pub(crate) fn spawn_transfer(&self, ty: &Ty, bound: &dyn Fn(&Ty, MarkerTrait) -> bool) -> bool {
        let mut visiting = MarkerDerivation::new(self, bound);
        visiting.spawn = true;
        self.derive_marker(ty, MarkerTrait::Send, &mut visiting)
    }

    /// An erased generator may be inside a record, closure or another frame.
    /// Follow only the members Send actually requires, never a callable's
    /// parameter types or a generator's yielded values.
    pub(crate) fn send_requires_written_generator(&self, ty: &Ty) -> bool {
        let mut proof = MarkerDerivation::new(self, &|_, _| false);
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
        // The newest question first, so that one path of ever larger instances
        // reaches its limit before its branches multiply.
        while let Some(id) = visiting.pending.pop() {
            if visiting.endless && !visiting.queries[0].proven {
                break;
            }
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

    /// Whether a use of `root` can reach ever larger instances: some
    /// parameter's argument is wrapped on its way back to the same parameter.
    /// A larger constant argument, or a parameter moved to another's place,
    /// reaches finitely many. What a projection stands for can't be read off the
    /// declarations; [`outgrows`] ends a walk that grows through one.
    fn instantiation_grows(&self, root: crate::TypeHead) -> bool {
        let mut flows: HashMap<_, HashSet<_>> = HashMap::default();
        let mut wraps = Vec::new();
        let mut seen = HashSet::from_iter([root]);
        let mut heads = vec![root];
        while let Some(head) = heads.pop() {
            let own = self.type_params.get(&head).map_or(&[][..], Vec::as_slice);
            let mut parts: Vec<&Ty> = self.type_fields.get(&head).into_iter().flatten().collect();
            while let Some(part) = parts.pop() {
                part.for_each_child(&mut |child| parts.push(child));
                let (used, args) = match part {
                    Ty::Named { head, args } => (*head, args),
                    _ => continue,
                };
                if seen.insert(used) {
                    heads.push(used);
                }
                for (from, parameter) in own.iter().enumerate() {
                    let parameter = Ty::param(*parameter);
                    for (to, arg) in args.iter().enumerate() {
                        if marker_type_contains(arg, &parameter) {
                            flows.entry((head, from)).or_default().insert((used, to));
                            if *arg != parameter {
                                wraps.push(((head, from), (used, to)));
                            }
                        }
                    }
                }
            }
        }
        wraps.into_iter().any(|(from, to)| {
            let mut reached = HashSet::from_iter([to]);
            let mut pending = vec![to];
            while let Some(place) = pending.pop() {
                for next in flows.get(&place).into_iter().flatten() {
                    if reached.insert(*next) {
                        pending.push(*next);
                    }
                }
            }
            reached.contains(&from)
        })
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
    mod derivation_properties;

    use super::*;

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
    fn only_a_use_that_keeps_growing_loses_its_markers() {
        let head = Ty::user_for_test("Chain", vec![]).head().unwrap();
        let params = ["A", "B"].map(crate::ParamHead::for_test);
        let [a, b] = params.map(Ty::param);
        let chain =
            |first: &Ty, second: &Ty| Ty::named_head(head, vec![first.clone(), second.clone()]);
        let pair = Ty::Tuple(vec![Ty::I64, Ty::I64]);
        let wrapped = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: Vec::new(),
            ret: Box::new(a.clone()),
        };
        for (rest, finite) in [
            (chain(&b, &b), true),
            (chain(&pair, &b), true),
            (chain(&vector(b.clone()), &pair), true),
            (chain(&vector(b.clone()), &a), false),
            (chain(&wrapped, &b), false),
        ] {
            let mut registry = TraitRegistry::new();
            registry.register_type_params(head, params.to_vec());
            registry.register_type(head, vec![a.clone(), b.clone(), vector(rest.clone())]);
            let used = chain(&Ty::I64, &pair);
            assert_eq!(registry.is_send(&used), finite, "holding {rest:?}");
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
