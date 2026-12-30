//! Ownership vocabulary and checked aggregate recipes of the semantic IR.
//!
//! All ownership is explicit in the op stream. An operand's mode **is the op it
//! feeds**; there is no side tag on a read.

use crate::model::{
    AggregateShapeRef, SemAggregateShape, SemParamPassing, SemVariantShape, ValueId, VariantShapeId,
};
use hew_parser::ast::Span;
use hew_types::{CloneKind, ResolvedTy, TypeInstanceKey, ValueClass};

/// The §6.2 fact table a module carries, as the ownership rules read it.
pub type TypeFactTable = std::collections::BTreeMap<TypeInstanceKey, hew_types::TypeFacts>;

/// One ordered aggregate field's ownership recipe.
///
/// This is derived solely from the exact concrete field type and the
/// checker-published fact row. Physical lowering may choose storage and ABI,
/// but it must consume this recipe instead of classifying a field again.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AggregateFieldRecipe {
    pub ty: ResolvedTy,
    pub own: OwnKind,
    pub clone: CloneKind,
}

/// Resolve one operation's exact ordered aggregate field types.
///
/// Tuple shapes are structural. Named records must carry a module-local shape
/// ID whose descriptor agrees with the operation's concrete aggregate type.
/// No consumer may reconstruct a record descriptor from its display name.
///
/// # Errors
///
/// Refuses a non-tuple structural shape, a missing/non-canonical record
/// ID, or a record descriptor whose concrete type differs from the operation.
pub fn aggregate_field_types(
    shape: AggregateShapeRef,
    aggregate_ty: &ResolvedTy,
    shapes: &[SemAggregateShape],
) -> Result<Vec<ResolvedTy>, String> {
    match shape {
        AggregateShapeRef::Tuple => match aggregate_ty {
            ResolvedTy::Tuple(fields) => Ok(fields.clone()),
            _ => Err(format!(
                "tuple aggregate operation has non-tuple type `{}`",
                aggregate_ty.user_facing()
            )),
        },
        AggregateShapeRef::Record(id) => {
            let descriptor = shapes
                .get(usize::try_from(id.0).map_err(|_| {
                    format!("aggregate shape {} exceeds the host index range", id.0)
                })?)
                .filter(|descriptor| descriptor.id == id)
                .ok_or_else(|| format!("aggregate shape {} is missing or non-canonical", id.0))?;
            if &descriptor.aggregate_ty != aggregate_ty {
                return Err(format!(
                    "aggregate shape {} describes `{}`, not `{}`",
                    id.0,
                    descriptor.aggregate_ty.user_facing(),
                    aggregate_ty.user_facing()
                ));
            }
            Ok(descriptor
                .fields
                .iter()
                .map(|field| field.ty.clone())
                .collect())
        }
    }
}

/// Derive the single ordered ownership/copy recipe for one concrete aggregate.
///
/// Missing field facts are a hard refusal. This service is shared by the SIR
/// verifier and physical lowering, so aggregate glue has one semantic input.
///
/// # Errors
///
/// Returns [`aggregate_field_types`]'s shape refusal or identifies the exact
/// concrete field type whose checker-published fact row is absent.
pub fn aggregate_field_recipes(
    shape: AggregateShapeRef,
    aggregate_ty: &ResolvedTy,
    shapes: &[SemAggregateShape],
    facts: &TypeFactTable,
) -> Result<Vec<AggregateFieldRecipe>, String> {
    aggregate_field_types(shape, aggregate_ty, shapes)?
        .into_iter()
        .map(|ty| {
            let row = facts.get(&TypeInstanceKey(ty.clone())).ok_or_else(|| {
                format!(
                    "aggregate field `{}` has no concrete type-fact row",
                    ty.user_facing()
                )
            })?;
            Ok(AggregateFieldRecipe {
                ty,
                own: OwnKind::of_class(row.class),
                clone: row.clone,
            })
        })
        .collect()
}

/// Resolve one exact variant's ordered payload types.
///
/// # Errors
///
/// Refuses a missing/non-canonical shape, a descriptor for a different enum
/// type, or an out-of-range declaration-order variant.
pub fn variant_field_types(
    shape: VariantShapeId,
    variant: u32,
    enum_ty: &ResolvedTy,
    shapes: &[SemVariantShape],
) -> Result<Vec<ResolvedTy>, String> {
    let descriptor = shapes
        .get(
            usize::try_from(shape.0)
                .map_err(|_| format!("variant shape {} exceeds the host index range", shape.0))?,
        )
        .filter(|descriptor| descriptor.id == shape)
        .ok_or_else(|| format!("variant shape {} is missing or non-canonical", shape.0))?;
    if !call_boundary_types_match(&descriptor.enum_ty, enum_ty) {
        return Err(format!(
            "variant shape {} describes `{}`, not `{}`",
            shape.0,
            descriptor.enum_ty.user_facing(),
            enum_ty.user_facing()
        ));
    }
    let variant = descriptor
        .variants
        .get(
            usize::try_from(variant)
                .map_err(|_| "variant index exceeds the host index range".to_string())?,
        )
        .ok_or_else(|| {
            format!(
                "variant {variant} is out of bounds for `{}` with {} variant(s)",
                enum_ty.user_facing(),
                descriptor.variants.len()
            )
        })?;
    Ok(variant
        .fields
        .iter()
        .map(|field| field.ty.clone())
        .collect())
}

/// Derive one exact variant's ordered ownership/copy recipes from the
/// checker-published type-fact rows.
///
/// # Errors
///
/// Returns [`variant_field_types`]'s descriptor refusal or identifies the
/// concrete payload type whose checker-published fact row is absent.
pub fn variant_field_recipes(
    shape: VariantShapeId,
    variant: u32,
    enum_ty: &ResolvedTy,
    shapes: &[SemVariantShape],
    facts: &TypeFactTable,
) -> Result<Vec<AggregateFieldRecipe>, String> {
    variant_field_types(shape, variant, enum_ty, shapes)?
        .into_iter()
        .map(|ty| {
            let row = facts.get(&TypeInstanceKey(ty.clone())).ok_or_else(|| {
                format!(
                    "variant field `{}` has no concrete type-fact row",
                    ty.user_facing()
                )
            })?;
            Ok(AggregateFieldRecipe {
                ty,
                own: OwnKind::of_class(row.class),
                clone: row.clone,
            })
        })
        .collect()
}

/// The ownership obligation carried by one SSA value (§1.2).
///
/// A pure function of the value's type class, except `Guaranteed`, which is not
/// a class at all: it is the kind of the result of `begin_borrow`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum OwnKind {
    /// No obligation; the value may be used any number of times.
    None,
    /// Exactly one consuming use per path.
    Owned,
    /// No obligation, and must not outlive the borrow scope that produced it.
    Guaranteed,
}

impl OwnKind {
    /// The kind of a runtime operation's loan result.
    ///
    /// A loan of a value the receiver still owns is `Guaranteed`: it carries
    /// no obligation of its own and must not outlive the receiver's loan. A
    /// concrete result type that carries no obligation at all was bit-copied
    /// out of the slot, so it ties to nothing and is an ordinary independent
    /// value. A generic template pins a borrowed read before its element types
    /// are known, so the exact instance is where this is decided.
    ///
    /// # Errors
    /// Returns the reason the result type has no ownership kind.
    pub fn of_loan_result(
        ty: &ResolvedTy,
        facts: &crate::ownership::TypeFactTable,
    ) -> Result<Self, String> {
        Ok(match Self::of_ty(ty, facts)? {
            Self::None => Self::None,
            _ => Self::Guaranteed,
        })
    }

    /// The §1.2 table, as a total function of the class.
    #[must_use]
    pub const fn of_class(class: ValueClass) -> Self {
        match class {
            ValueClass::BitCopy | ValueClass::View => Self::None,
            ValueClass::CowValue
            | ValueClass::PersistentShare
            | ValueClass::AffineHandle
            | ValueClass::AffineResource
            | ValueClass::Linear => Self::Owned,
        }
    }

    /// The §1.2 kind of a value of `ty`, read out of the module's fact table.
    ///
    /// The lowering that writes `own` onto a definition reads the class the
    /// checker decided rather than deciding one of its own, so a value's kind
    /// cannot be settled by one rule and audited by another.
    ///
    /// # Errors
    ///
    /// Returns a fail-closed missing-facts error. Concrete fact expansion must
    /// happen through `hew_types::TypeFactService` before a value is built.
    pub fn of_ty(ty: &ResolvedTy, facts: &TypeFactTable) -> Result<Self, String> {
        facts
            .get(&TypeInstanceKey(ty.clone()))
            .map(|row| Self::of_class(row.class))
            .ok_or_else(|| {
                format!(
                    "SIR cannot decide the ownership kind of `{}`: concrete type facts are missing",
                    ty.user_facing()
                )
            })
    }

    /// The §1.2 kind of a parameter, which is its ABI slot before it is its
    /// type's class.
    ///
    /// Shared and exclusive borrow slots are `Guaranteed` for the whole body
    /// because the caller keeps the obligation. Consuming slots require an
    /// owning concrete type and transfer its obligation to the callee.
    ///
    /// # Errors
    ///
    /// Returns [`OwnKind::of_ty`]'s refusal for a non-borrow slot whose type
    /// has no decidable class.
    pub fn of_param(
        ty: &ResolvedTy,
        passing: SemParamPassing,
        facts: &TypeFactTable,
    ) -> Result<Self, String> {
        match passing {
            SemParamPassing::Borrow | SemParamPassing::BorrowMut => Ok(Self::Guaranteed),
            SemParamPassing::Consume => {
                let own = Self::of_ty(ty, facts)?;
                if own != Self::Owned {
                    return Err("consuming parameter requires an owning concrete type".to_string());
                }
                Ok(own)
            }
            SemParamPassing::ReadOnly => Self::of_ty(ty, facts),
        }
    }
}

/// Module-local identity of a memory place (§1.3 `alloc_place`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PlaceId(pub u32);

/// One place a function body can address.
///
/// The origin records who owns the place and its exit obligations.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlaceDecl {
    pub id: PlaceId,
    pub ty: ResolvedTy,
    pub origin: PlaceOrigin,
}

/// Whether a program cannot tell how many holders a value of `class` has or
/// when one of them is released.
///
/// Every rewrite that shortens a holder's lifetime or merges two copies into
/// one owner, such as moving a local out at its last read or lending a
/// collection element instead of copying it, applies only to such a class.
/// A value that reaches an `Rc`, a `Weak` or a resource is `AffineResource`:
/// `strong_count()`, `Weak.upgrade()` and `close()` show its holders, so
/// each copy the body writes must stay a holder until its own scope ends.
#[must_use]
pub(crate) fn holders_are_silent(class: ValueClass) -> bool {
    matches!(class, ValueClass::BitCopy | ValueClass::CowValue)
}

/// An explicit value or place dependency. Projection parents and local loans
/// use the same identity vocabulary; neither invents another owning value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PlaceBase {
    Value(ValueId),
    Place(PlaceId),
}

/// The owner reached through a checked place path.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum OwnerRoot {
    Value(ValueId),
    Local(PlaceId),
    Session(PlaceId),
}

/// The semantic owner of a memory place, without a physical field offset.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PlaceOrigin {
    Local,
    Runtime,
    /// A typed binding owned by the surrounding interactive session. Its
    /// initialized state survives the entry's normal and failure exits.
    Session {
        context: ValueId,
        slot: u32,
        contents: hew_types::session::SessionContents,
    },
    /// State protected by the enclosing strict actor turn. `initialized`
    /// is false only in the actor's `init` body for a field init owns
    /// (D447): that seat holds no value until init's first store.
    ActorState {
        actor: crate::ActorId,
        state: ValueId,
        field: u32,
        initialized: bool,
    },
    /// An initialized field of this closure body's explicit receiver.
    Capture {
        environment: ValueId,
        field: u32,
    },
    /// One exact field of the immediate aggregate base. Resolving that base
    /// supplies the unique owning root; it is not repeated on each child.
    Aggregate {
        base: PlaceBase,
        shape: AggregateShapeRef,
        field: u32,
    },
}

/// Module-local interned identity of a `string` literal (§1.3.1).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct StringLiteralId(pub u32);

/// Module-local interned identity of a `bytes` literal (§1.3.1).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BytesLiteralId(pub u32);

/// Which language-visible trap a `Trap` terminator transfers control to.
///
/// Closed and matched with no wildcard arm anywhere, so a kind added by a later
/// phase is a compile error rather than a silently-handled case.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum TrapKind {
    HeapExceeded,
    /// Private delivery completion, normalized before actor fault reporting.
    ActorRefused,
    IntegerOverflow,
    DivideByZero,
    SignedMinDivNegOne,
    ShiftOutOfRange,
    IndexOutOfBounds,
}

#[must_use]
pub const fn runtime_failure_trap_kind(
    failure: hew_types::RuntimeLogicalFailure,
) -> Option<TrapKind> {
    match failure {
        hew_types::RuntimeLogicalFailure::HeapExceeded => Some(TrapKind::HeapExceeded),
        hew_types::RuntimeLogicalFailure::IndexOutOfBounds
        | hew_types::RuntimeLogicalFailure::BoundsFault => Some(TrapKind::IndexOutOfBounds),
        hew_types::RuntimeLogicalFailure::IntegerOverflow => Some(TrapKind::IntegerOverflow),
        hew_types::RuntimeLogicalFailure::CallbackFault
        | hew_types::RuntimeLogicalFailure::RcUnavailable => None,
    }
}

/// Exact language-visible failures for a checked binary integer operation.
///
/// This is the semantic authority shared by SIR construction, verification
/// and the physical consumer. A backend may choose how to test these
/// conditions, but it may neither add nor omit a failure edge.
#[must_use]
pub fn checked_binary_failure_kinds(
    op: hew_parser::ast::BinaryOp,
    ty: &ResolvedTy,
) -> Option<&'static [TrapKind]> {
    use hew_parser::ast::BinaryOp;

    const OVERFLOW: &[TrapKind] = &[TrapKind::IntegerOverflow];
    const DIV_UNSIGNED: &[TrapKind] = &[TrapKind::DivideByZero];
    const DIV_SIGNED: &[TrapKind] = &[TrapKind::DivideByZero, TrapKind::SignedMinDivNegOne];
    const SHIFT: &[TrapKind] = &[TrapKind::ShiftOutOfRange];

    if ty.is_builtin(hew_types::BuiltinType::Timestamp) {
        return matches!(op, BinaryOp::Add | BinaryOp::Subtract).then_some(OVERFLOW);
    }
    if *ty == ResolvedTy::Instant {
        return matches!(op, BinaryOp::Add | BinaryOp::Subtract).then_some(OVERFLOW);
    }
    if !ty.is_integer() && *ty != ResolvedTy::Duration {
        return None;
    }
    match op {
        BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply => Some(OVERFLOW),
        BinaryOp::Divide | BinaryOp::Modulo
            if ty.is_signed_integer() || *ty == ResolvedTy::Duration =>
        {
            Some(DIV_SIGNED)
        }
        BinaryOp::Divide | BinaryOp::Modulo => Some(DIV_UNSIGNED),
        BinaryOp::Shl | BinaryOp::Shr => Some(SHIFT),
        BinaryOp::Equal
        | BinaryOp::NotEqual
        | BinaryOp::Less
        | BinaryOp::LessEqual
        | BinaryOp::Greater
        | BinaryOp::GreaterEqual
        | BinaryOp::And
        | BinaryOp::Or
        | BinaryOp::BitAnd
        | BinaryOp::BitOr
        | BinaryOp::BitXor
        | BinaryOp::Range
        | BinaryOp::RangeInclusive
        | BinaryOp::WrappingAdd
        | BinaryOp::WrappingSub
        | BinaryOp::WrappingMul => None,
    }
}

/// Check the operand and result relation for admitted checked arithmetic.
/// Duration arithmetic uses signed nanoseconds; scaling currently admits i64.
#[must_use]
pub fn checked_binary_types_match(
    op: hew_parser::ast::BinaryOp,
    lhs: &ResolvedTy,
    rhs: &ResolvedTy,
    result: &ResolvedTy,
) -> bool {
    use hew_parser::ast::BinaryOp;
    use ResolvedTy::{Duration, Instant, I64};
    let timestamp = |ty: &ResolvedTy| ty.is_builtin(hew_types::BuiltinType::Timestamp);
    if timestamp(lhs) || timestamp(rhs) {
        return match op {
            BinaryOp::Add => {
                (timestamp(lhs) && *rhs == Duration && result == lhs)
                    || (*lhs == Duration && timestamp(rhs) && result == rhs)
            }
            BinaryOp::Subtract => {
                (timestamp(lhs) && *rhs == Duration && result == lhs)
                    || (timestamp(lhs) && timestamp(rhs) && *result == Duration)
            }
            _ => false,
        };
    }
    if lhs.is_integer() && lhs == rhs && lhs == result {
        return true;
    }
    matches!(
        (op, lhs, rhs, result),
        (
            BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Modulo,
            Duration,
            Duration,
            Duration
        ) | (
            BinaryOp::Multiply | BinaryOp::Divide,
            Duration,
            I64,
            Duration
        ) | (BinaryOp::Multiply, I64, Duration, Duration)
            | (BinaryOp::Divide, Duration, Duration, I64)
            // Advancing or rewinding an instant by a duration keeps the
            // instant, and the gap between two instants is a duration.
            | (BinaryOp::Add | BinaryOp::Subtract, Instant, Duration, Instant)
            | (BinaryOp::Add, Duration, Instant, Instant)
            | (BinaryOp::Subtract, Instant, Instant, Duration)
    )
}

/// Function-local identity of a lexical structured-task lifetime.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TaskScopeId(pub u32);

/// Which runtime operation a `Suspend` terminator parks on (§1.5).
///
/// One variant per spelling in the SIR `SuspendKind` column of §1.5's kind
/// table, matched with no wildcard arm, so a new kind is a compile error.
///
/// Two spellings are open questions, kept as one variant each:
///
/// - `Yield` is on two §1.5 rows: a `gen fn` body yields by `Move`, a
///   `receive gen fn` body by `Snapshot` (the pump sends it across an actor
///   boundary). One kind cannot carry both modes.
/// - `Select` and `Timeout` share a row although §1.5 says "the deadline form
///   is a second arm, not a second kind".
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SuspendKind {
    /// An owned permit acquisition over the semaphore's shared state.
    SemaphoreAcquire {
        operation: hew_types::runtime_call::SemaphoreOp,
    },
    /// An owned native request with an exact result and input-loan contract.
    NativeIo {
        operation: hew_types::runtime_call::AsyncIoOp,
    },
    /// A pool call. The checked job contract identifies any exclusive loan
    /// that must drain before cancellation can resume the caller.
    Offload {
        function: crate::OffloadId,
    },
    Await,
    RestartWait,
    ActorSend,
    Ask {
        actor: crate::ActorId,
        message: u32,
        /// Admission behaviour for this call when the destination mailbox is
        /// full: `Wait` parks the caller, `Reject` refuses the call.
        policy: hew_types::actor_delivery::SendPolicy,
        /// The input is the sealed request owner instead of fresh arguments.
        sealed: bool,
    },
    /// An imported actor ask to the actor's checked remote member. The request
    /// is encoded before the caller parks; the reply is decoded on resume.
    ServiceAcquire {
        actor: crate::ActorId,
        operation: hew_types::runtime_call::ServiceOp,
    },
    Read,
    Accept,
    /// A stream consumer takes the next element. `park` is the `recv()`
    /// contract: an exhausted stream with a live producer parks the
    /// coroutine. `try_recv()` is the same take with `park: false` — an empty
    /// stream resumes immediately with `None`.
    StreamNext {
        park: bool,
    },
    /// A stream producer transfers one element into the sink. `park` is the
    /// `send()` contract: a full pipe parks the coroutine, and a socket write
    /// deadline resumes on the third, `timed_out` edge carrying the bytes of
    /// the item the OS took. `try_send()` is the same transfer with
    /// `park: false` — a full pipe resumes at once on its third, `full` edge.
    StreamSend {
        park: bool,
    },
    CallClosure,
    /// Each borrowed source has one index. A timed connection also carries
    /// a copied absolute expiry immediately after the handle. An optional
    /// final duration belongs to the separate `after` arm.
    Select {
        has_timeout: bool,
        order: crate::TaskSelectionOrder,
    },
    Timeout,
    Join {
        scope: TaskScopeId,
        mode: TaskScopeJoinMode,
    },
    ScopeDeadline,
    Yield,
    GeneratorNext {
        may_wait: bool,
    },
    /// Drain owned children through the existing place leaf mask or SSA owner.
    Sleep,
    SleepUntil,
}

/// The scope drain carries both cancellation intent and fault preservation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum TaskScopeJoinMode {
    Wait,
    CancelLosers,
    PropagateFault,
}

impl TaskScopeJoinMode {
    #[must_use]
    pub const fn preserves_fault(self) -> bool {
        matches!(self, Self::PropagateFault)
    }
}

/// How an owning value crosses an actor or task boundary (§2 rule 5).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SnapshotDecision {
    Share,
    DeepCopy,
    Transfer,
}

/// The total ownership decision for one semantic boundary operand.
///
/// This is carried only by call, return, and suspension boundary shapes. Plain
/// [`crate::Operand`] remains a value use with no generic mode field, and
/// construction has no absent, default, or undecided state.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum BoundaryDecision {
    Borrow,
    /// Exclusive access to caller-owned storage until the call has drained.
    BorrowMut,
    Copy,
    Move,
    Snapshot(SnapshotDecision),
}

/// Function-local identity of one source binding.
///
/// This is distinct from HIR's binding identity: SIR assigns it from the
/// deterministic [`crate::SemFunction::bindings`] order after specialization.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BindingId(pub u32);

/// The semantic storage a source binding names.
///
/// A closed target keeps value aliases and materialized place roots in the one
/// ordered binding table, rather than copying source provenance onto places or
/// stores.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum BindingTarget {
    Value(ValueId),
    Place(PlaceId),
}

/// One source binding, and the value or place it names.
///
/// §1.6 separates a user-facing wall from an internal error by asking whether
/// the offending value is named by a source binding, and rule 6a needs the
/// binding's mutability.
///
/// A binding is not a property of a value: `let alias = x` names the value `x`
/// already names, so one value carries as many bindings as the source wrote.
/// Recording the name on the definition instead kept only the first, and every
/// later alias vanished. The function carries the bindings in source order, and
/// a value's user-facing name is its most recent binding
/// ([`crate::SemFunction::binding_naming`]).
pub use hew_hir::BindingOrigin;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Binding {
    /// Original declaration shared by all SSA versions of a source local.
    pub hir_id: Option<hew_hir::BindingId>,
    pub id: BindingId,
    pub name: String,
    pub span: Span,
    pub mutable: bool,
    pub target: BindingTarget,
    pub origin: BindingOrigin,
}

/// The element type of an exact `Stream<T>`.
#[must_use]
pub fn stream_element(ty: &ResolvedTy) -> Option<&ResolvedTy> {
    match ty {
        ResolvedTy::Named {
            head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Stream),
            args,
            ..
        } if args.len() == 1 => args.first(),
        _ => None,
    }
}

/// The element type of an exact `Sink<T>`.
#[must_use]
pub fn sink_element(ty: &ResolvedTy) -> Option<&ResolvedTy> {
    match ty {
        ResolvedTy::Named {
            head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Sink),
            args,
            ..
        } if args.len() == 1 => args.first(),
        _ => None,
    }
}

/// Whether two checked types are the same value at a call boundary.
#[must_use]
pub fn call_boundary_types_match(left: &ResolvedTy, right: &ResolvedTy) -> bool {
    left == right
}

/// The shared element type of one pipe's `Stream<T>` and `Sink<T>` halves.
#[must_use]
pub fn pipe_parts<'a>(stream: &'a ResolvedTy, sink: &ResolvedTy) -> Option<&'a ResolvedTy> {
    let element = stream_element(stream)?;
    (sink_element(sink) == Some(element)).then_some(element)
}

#[cfg(test)]
mod tests {
    use super::OwnKind;
    use hew_types::ValueClass;

    /// §1.2's table: the obligation is a function of the class, and the two
    /// no-obligation classes are exactly `BitCopy` and `View`.
    #[test]
    fn own_kind_follows_the_class_table() {
        assert_eq!(OwnKind::None, OwnKind::of_class(ValueClass::BitCopy));
        assert_eq!(OwnKind::None, OwnKind::of_class(ValueClass::View));
        assert_eq!(OwnKind::Owned, OwnKind::of_class(ValueClass::CowValue));
        assert_eq!(
            OwnKind::Owned,
            OwnKind::of_class(ValueClass::PersistentShare)
        );
        assert_eq!(
            OwnKind::Owned,
            OwnKind::of_class(ValueClass::AffineResource)
        );
        assert_eq!(OwnKind::Owned, OwnKind::of_class(ValueClass::Linear));
    }

    /// A `Named` with no published row and no builtin discriminator has no
    /// class in the empty declaration context, so SIR refuses it. The name
    /// decides nothing: a user `Location`, whose name is in the builtin table,
    /// is refused exactly as an identically-shaped `Handle` is.
    #[test]
    fn a_named_type_with_no_row_refuses_whether_or_not_its_name_is_a_builtin() {
        let none = super::TypeFactTable::new();
        for name in ["Location", "Handle"] {
            let ty = hew_types::ResolvedTy::user_for_test(name, Vec::new());
            let error = OwnKind::of_ty(&ty, &none)
                .expect_err("a type with no row and no declaration has no ownership kind");
            assert!(error.contains(name), "{error}");
        }
    }

    /// `Guaranteed` is not a class: no class maps to it. It is minted only by
    /// `begin_borrow`.
    #[test]
    fn no_class_produces_guaranteed() {
        for class in [
            ValueClass::BitCopy,
            ValueClass::View,
            ValueClass::CowValue,
            ValueClass::PersistentShare,
            ValueClass::AffineHandle,
            ValueClass::AffineResource,
            ValueClass::Linear,
        ] {
            assert_ne!(OwnKind::Guaranteed, OwnKind::of_class(class));
        }
    }
}
