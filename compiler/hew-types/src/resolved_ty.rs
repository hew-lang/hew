//! Checker output boundary type.
//!
//! `ResolvedTy` is the concrete, fully-resolved form of a type after the
//! checker has finished inference, defaulted numeric literals, and rejected
//! any leaked inference or error nodes. It is the wire-level form that
//! crosses from `hew-types` into `hew-mir`, `hew-codegen`, and
//! `hew-lsp` — none of those downstream consumers should ever observe
//! `Ty::Var`, `Ty::Error`, `Ty::IntLiteral`, or `Ty::FloatLiteral`.
//!
//! The single authorized entry point for constructing a `ResolvedTy` from
//! a checker-internal `Ty` is [`ResolvedTy::from_ty`]. It fails closed on
//! any checker-internal state and never silently coerces. Callers are
//! expected to have already run [`Ty::materialize_literal_defaults`] (the
//! existing boundary pass) on the input; an unmaterialized literal is a
//! converter error, not a successful default.

use std::fmt;

use crate::builtin_type::BuiltinType;
use crate::ty::{TraitObjectBound, Ty, TypeHead, TypeVar};
use crate::{CallableCapabilities, DefTable, NominalId};

/// A concrete use of a declared nominal type.
///
/// `nominal` is the declaration identity; `args` are an instance payload and
/// are never folded into a leaf-name lookup key.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct NominalInstance {
    pub nominal: NominalId,
    pub args: Vec<ResolvedTy>,
}

/// The receiver instance an impl block is registered under and dispatched through.
///
/// Builtin and primitive receivers key on `TypeHead::Builtin(BuiltinType)`,
/// avoiding synthetic declaration rows; user nominals and actors key on
/// `TypeHead::Nominal`. A tuple's arguments are its elements and an array's
/// single argument is its element type.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ReceiverInstance {
    pub head: ReceiverHead,
    pub args: Vec<ResolvedTy>,
}

/// How a blanket impl's receiver is spelled where a declared type would give
/// its path. No type can be declared under this name.
pub const ANY_RECEIVER: &str = "$any";

/// What an impl's receiver type is, apart from its arguments. Tuples and
/// arrays have no declaration, so they are heads of their own.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReceiverHead {
    Type(TypeHead),
    Tuple,
    /// A fixed array of this length.
    Array(u64),
    /// Every type: the bare parameter a blanket impl targets.
    Any,
}

impl From<TypeHead> for ReceiverHead {
    fn from(head: TypeHead) -> Self {
        Self::Type(head)
    }
}

impl ReceiverHead {
    /// The declaration of a named receiver; a tuple or array has none.
    #[must_use]
    pub fn declaration(self, defs: &crate::DefTable) -> Option<crate::NominalId> {
        match self {
            Self::Type(head) => head.declaration(defs),
            Self::Tuple | Self::Array(_) | Self::Any => None,
        }
    }

    #[must_use]
    pub fn spelling(self) -> &'static str {
        match self {
            Self::Type(head) => head.spelling(),
            Self::Tuple => "tuple",
            Self::Array(_) => "array",
            Self::Any => ANY_RECEIVER,
        }
    }

    /// The declaration path or spelling an impl receiver of this head is
    /// keyed and emitted under.
    #[must_use]
    pub fn receiver_path(self, defs: &crate::DefTable) -> &str {
        self.declaration(defs).map_or_else(
            || self.spelling(),
            |nominal| defs.path(nominal.declaration()),
        )
    }
}

impl ReceiverInstance {
    /// Reconstruct the concrete receiver type this impl instance keys.
    #[must_use]
    pub fn to_resolved_ty(&self) -> ResolvedTy {
        let head = match self.head {
            ReceiverHead::Type(head) => head,
            ReceiverHead::Tuple => return ResolvedTy::Tuple(self.args.clone()),
            ReceiverHead::Array(length) => {
                let [element] = self.args.as_slice() else {
                    unreachable!("an array receiver has one element type");
                };
                return ResolvedTy::Array(Box::new(element.clone()), length);
            }
            ReceiverHead::Any => {
                let [parameter] = self.args.as_slice() else {
                    unreachable!("a blanket receiver is one type parameter");
                };
                return parameter.clone();
            }
        };
        match (head, self.args.as_slice()) {
            (TypeHead::Builtin(BuiltinType::I8), []) => ResolvedTy::I8,
            (TypeHead::Builtin(BuiltinType::I16), []) => ResolvedTy::I16,
            (TypeHead::Builtin(BuiltinType::I32), []) => ResolvedTy::I32,
            (TypeHead::Builtin(BuiltinType::I64), []) => ResolvedTy::I64,
            (TypeHead::Builtin(BuiltinType::U8), []) => ResolvedTy::U8,
            (TypeHead::Builtin(BuiltinType::U16), []) => ResolvedTy::U16,
            (TypeHead::Builtin(BuiltinType::U32), []) => ResolvedTy::U32,
            (TypeHead::Builtin(BuiltinType::U64), []) => ResolvedTy::U64,
            (TypeHead::Builtin(BuiltinType::Isize), []) => ResolvedTy::Isize,
            (TypeHead::Builtin(BuiltinType::Usize), []) => ResolvedTy::Usize,
            (TypeHead::Builtin(BuiltinType::F32), []) => ResolvedTy::F32,
            (TypeHead::Builtin(BuiltinType::F64), []) => ResolvedTy::F64,
            (TypeHead::Builtin(BuiltinType::Bool), []) => ResolvedTy::Bool,
            (TypeHead::Builtin(BuiltinType::Char), []) => ResolvedTy::Char,
            (TypeHead::Builtin(BuiltinType::String), []) => ResolvedTy::String,
            (TypeHead::Builtin(BuiltinType::Bytes), []) => ResolvedTy::Bytes,
            (TypeHead::Builtin(BuiltinType::Duration), []) => ResolvedTy::Duration,
            (TypeHead::Builtin(BuiltinType::Instant), []) => ResolvedTy::Instant,
            _ => ResolvedTy::Named {
                head,
                args: self.args.clone(),
                is_opaque: false,
            },
        }
    }
}

/// A fully-resolved, concrete type that has crossed the checker output
/// boundary.
///
/// Variants mirror [`Ty`] except for the four checker-internal states that
/// are unrepresentable at the boundary:
///
/// - `Var(_)` — unresolved inference variable
/// - `Error` — error-recovery placeholder
/// - `IntLiteral` — an integer literal type no use has fixed
/// - `FloatLiteral` — a float literal type no use has fixed
///
/// Producing a `ResolvedTy` therefore proves at the type level that none of
/// those four states leaked past the checker.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ResolvedTy {
    /// A quantified callable; its captured environment is independent of its binders.
    GenericCallable {
        parameters: Vec<crate::CallableTypeParameter<ResolvedTraitBound>>,
        callable: Box<ResolvedTy>,
    },
    /// 8-bit signed integer
    I8,
    /// 16-bit signed integer
    I16,
    /// 32-bit signed integer
    I32,
    /// 64-bit signed integer
    I64,
    /// 8-bit unsigned integer
    U8,
    /// 16-bit unsigned integer
    U16,
    /// 32-bit unsigned integer
    U32,
    /// 64-bit unsigned integer
    U64,
    /// Platform-sized signed integer: 32-bit on WASM32, 64-bit on native.
    Isize,
    /// Platform-sized unsigned integer: 32-bit on WASM32, 64-bit on native.
    Usize,
    /// 32-bit floating point
    F32,
    /// 64-bit floating point
    F64,
    /// Boolean
    Bool,
    /// Unicode character
    Char,
    /// UTF-8 string
    String,
    /// Ref-counted byte buffer
    Bytes,
    /// Ref-counted cancellation token handle.
    CancellationToken,
    /// Duration in nanoseconds (distinct from i64)
    Duration,
    /// Monotonic timestamp in nanoseconds (distinct from i64)
    Instant,
    /// Unit type (void)
    Unit,
    /// Never type (diverging, `!`)
    Never,
    /// Tuple type: `(T1, T2, ...)`
    Tuple(Vec<ResolvedTy>),
    /// Fixed-size array: `[T; N]`
    Array(Box<ResolvedTy>, u64),
    /// Slice: `[T]`
    Slice(Box<ResolvedTy>),
    /// Inferred generator producer evidence, retained through specialization.
    /// Physical verification discharges its conditional transfer capability.
    Generator {
        yields: Box<ResolvedTy>,
        returns: Box<ResolvedTy>,
        producers: Vec<crate::ty::GeneratorProducer<ResolvedTy>>,
    },
    /// Named types (structs, enums, actors, type params).
    Named {
        /// The identity the name resolved to: a declared nominal, an actor
        /// handle, a compiler builtin or a generic binder. Propagated
        /// round-trip-totally from `Ty::Named.head`.
        head: crate::TypeHead,
        /// Generic type arguments
        args: Vec<ResolvedTy>,
        /// Materialized declaration opacity for ABI/layout consumers. Producers
        /// derive it from the checked nominal declaration; it is not a separate
        /// instance mode or an alternative to the declaration's ownership facts.
        is_opaque: bool,
    },
    /// Function type: `fn(T1, T2) -> R`.
    Function {
        /// Invocation and duplication guarantees of this callable value.
        capabilities: crate::CallableCapabilities,
        /// Parameter types
        params: Vec<crate::CallableParameter<ResolvedTy>>,
        /// Return type
        ret: Box<ResolvedTy>,
    },
    /// Closure type: like `Function` with captured variable types tracked.
    Closure {
        /// Invocation and duplication guarantees of this concrete closure.
        capabilities: crate::CallableCapabilities,
        /// Parameter types
        params: Vec<crate::CallableParameter<ResolvedTy>>,
        /// Return type
        ret: Box<ResolvedTy>,
        /// Types of captured variables from the enclosing scope
        captures: Vec<ResolvedTy>,
    },
    /// Pointer types (FFI).
    Pointer {
        /// Whether the pointer is mutable
        is_mutable: bool,
        /// Pointee type
        pointee: Box<ResolvedTy>,
    },
    /// Immutable foreign boundary view `&T` (see [`Ty::Borrow`]). Non-owning,
    /// classified `View`, and represented as one pointer word at the ABI.
    Borrow {
        /// Foreign-view pointee type.
        pointee: Box<ResolvedTy>,
    },
    /// Trait object: `dyn Trait` or `dyn (Trait1 + Trait2)`.
    TraitObject {
        /// Trait bounds
        traits: Vec<ResolvedTraitBound>,
    },
    /// Compiler-internal type for a running child task whose result has type
    /// `T`. Produced exclusively by HIR lowering of `fork name = call_expr`
    /// inside a `fork{}` body; never user-nameable (the parser has no grammar
    /// production for `Task<T>` as a type annotation).
    ///
    /// Display: `<task<T>>` (angle brackets signal compiler-internal origin;
    /// implemented via `to_ty()` → `Ty::Task` → `Ty::render`).
    Task(Box<ResolvedTy>),
    /// An abstract generic type parameter, e.g. the `T` in `fn id<T>(x: T) -> T`.
    ///
    /// This is the single type-identity authority for an abstract parameter:
    /// an unsubstituted `T` is represented *structurally*
    /// here rather than via a parallel side-table. A `ResolvedTy::TypeParam`
    /// is a concrete, boundary-legal type — it carries no inference or
    /// error state — but it stands for a type that is not yet known. It is
    /// produced when a polymorphic body is lowered without a concrete
    /// monomorphization substitution (the generic-origin form);
    /// monomorphization later replaces it with a concrete `ResolvedTy`.
    ///
    /// Construction from a checker-internal [`Ty`] requires the declared
    /// type-parameter scope — see [`ResolvedTy::from_ty`].
    /// The unscoped [`ResolvedTy::from_ty`] never produces this variant (a
    /// bare `Ty::Named` is indistinguishable from a no-argument user type
    /// without that scope), so its behaviour is unchanged.
    ///
    /// Display: the bare parameter name (`T`), via `to_ty()` →
    /// `Ty::Named { name, args: [], builtin: None }`.
    TypeParam {
        /// The declaration-owned binder, including its display spelling.
        name: crate::ParamHead,
    },
}

/// A single trait bound in a resolved trait object. Its identity is
/// `trait_id`; `trait_name` is display data only.
#[derive(Debug, Clone)]
pub struct ResolvedTraitBound {
    /// Trait name
    pub trait_name: String,
    /// See [`crate::ty::TraitObjectBound::trait_id`].
    pub trait_id: Option<crate::DefId>,
    /// Resolved type arguments
    pub args: Vec<ResolvedTy>,
    /// Resolved associated-type bindings, sorted by associated-type name.
    pub assoc_bindings: Vec<(String, ResolvedTy)>,
}

impl PartialEq for ResolvedTraitBound {
    fn eq(&self, other: &Self) -> bool {
        self.trait_id == other.trait_id
            && self.args == other.args
            && self.assoc_bindings == other.assoc_bindings
    }
}

impl Eq for ResolvedTraitBound {}

impl PartialOrd for ResolvedTraitBound {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for ResolvedTraitBound {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.trait_id
            .cmp(&other.trait_id)
            .then_with(|| self.args.cmp(&other.args))
            .then_with(|| self.assoc_bindings.cmp(&other.assoc_bindings))
    }
}

impl std::hash::Hash for ResolvedTraitBound {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.trait_id.hash(state);
        self.args.hash(state);
        self.assoc_bindings.hash(state);
    }
}

/// Reasons a checker-internal [`Ty`] cannot cross the boundary as a
/// [`ResolvedTy`].
///
/// Each variant corresponds to exactly one unrepresentable `Ty` state.
/// Conversion short-circuits on the first offender it encounters during
/// the recursive descent, so the carried span/identity is the innermost
/// leaked node.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BoundaryError {
    /// A `Ty::Var` leaked past inference without being resolved.
    UnresolvedInference {
        /// The leaked inference variable's id, for diagnostics.
        var: TypeVar,
    },
    /// A `Ty::Error` node from error recovery reached the boundary.
    TaintedError,
    /// A `Ty::IntLiteral` or `Ty::FloatLiteral` reached the boundary
    /// without being defaulted via [`Ty::materialize_literal_defaults`].
    UnmaterializedLiteral {
        /// Whether the literal was an integer (`true`) or float (`false`).
        is_integer: bool,
    },
    /// A [`Ty::Named`] reached `from_ty_strict_generic_args` with a type
    /// argument count that differs from the expected arity.
    GenericArityMismatch {
        /// Number of type arguments that were expected.
        expected: usize,
        /// Number of type arguments that were actually present.
        got: usize,
    },
    /// A [`Ty::AssocType`] projection survived past type-checking. Such a
    /// projection must be collapsed (via the impl's `type Bar = X` binding)
    /// before crossing the checker→HIR boundary; reaching this point means
    /// monomorphization did not resolve the projection.
    UnresolvedAssocProjection {
        /// Trait that declares the associated type.
        trait_name: String,
        /// Associated-type name (e.g. `"Item"`).
        assoc_name: String,
    },
}

impl fmt::Display for BoundaryError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            BoundaryError::UnresolvedInference { var } => {
                write!(f, "unresolved inference variable {var} leaked to boundary")
            }
            BoundaryError::TaintedError => {
                write!(f, "error-recovery placeholder leaked to boundary")
            }
            BoundaryError::UnmaterializedLiteral { is_integer: true } => {
                write!(f, "integer literal not defaulted before boundary")
            }
            BoundaryError::UnmaterializedLiteral { is_integer: false } => {
                write!(f, "float literal not defaulted before boundary")
            }
            BoundaryError::GenericArityMismatch { expected, got } => {
                write!(
                    f,
                    "generic arity mismatch: expected {expected} type argument(s), got {got}"
                )
            }
            BoundaryError::UnresolvedAssocProjection {
                trait_name,
                assoc_name,
            } => {
                write!(
                    f,
                    "unresolved associated-type projection `{trait_name}.{assoc_name}` leaked to boundary"
                )
            }
        }
    }
}

impl std::error::Error for BoundaryError {}

impl ResolvedTy {
    /// Suggested bound for a second owner of a plain trait object.
    #[must_use]
    pub fn shared_object_alternative(&self) -> Option<String> {
        self.to_ty().shared_object_alternative()
    }

    /// Whether a trait object shares a counted box on copy.
    #[must_use]
    pub fn is_shared_trait_object(&self) -> bool {
        matches!(self, Self::TraitObject { traits } if TraitObjectBound::shares_box(traits.iter().map(|bound| bound.trait_id)))
    }

    /// The callable signature and environment beneath its own quantifiers.
    #[must_use]
    pub fn callable_body(&self) -> &Self {
        match self {
            Self::GenericCallable { callable, .. } => callable.callable_body(),
            _ => self,
        }
    }

    /// Substitute free source binders while preserving nested quantifiers.
    #[must_use]
    pub fn substitute_type_params(
        &self,
        parameters: &[crate::ParamHead],
        arguments: &[Self],
    ) -> Self {
        debug_assert_eq!(
            parameters.len(),
            arguments.len(),
            "type substitution arity mismatch"
        );
        substitute_type_params(self, parameters, arguments)
    }

    /// Substitute one checked application of a quantified callable.
    #[must_use]
    pub fn instantiate_callable(&self, arguments: &[Self]) -> Option<Self> {
        let Self::GenericCallable {
            parameters,
            callable,
        } = self
        else {
            return None;
        };
        if parameters.len() != arguments.len() {
            return None;
        }
        let parameters: Vec<_> = parameters
            .iter()
            .map(|parameter| parameter.parameter)
            .collect();
        Some(substitute_type_params(callable, &parameters, arguments))
    }

    /// The actor declaration an actor-handle type names, with the actor's own
    /// type arguments.
    ///
    /// An actor is the type of its handle, so the handle carries the actor's
    /// nominal identity directly. This is deliberately separate from
    /// `nominal_instance`: a handle is an opaque pointer, never a record whose
    /// fields a consumer may walk.
    #[must_use]
    pub fn actor_handle_instance(&self) -> Option<NominalInstance> {
        match self {
            Self::Named {
                head: TypeHead::Actor(actor),
                args,
                ..
            } => Some(NominalInstance {
                nominal: actor.id,
                args: args.clone(),
            }),
            _ => None,
        }
    }

    /// The handle type of an actor named by a bare nominal carrier.
    #[must_use]
    pub fn actor_handle_from_nominal(nominal: &ResolvedTy) -> Option<ResolvedTy> {
        let ResolvedTy::Named {
            head: TypeHead::Nominal(actor) | TypeHead::Actor(actor),
            args,
            ..
        } = nominal
        else {
            return None;
        };
        Some(ResolvedTy::Named {
            head: TypeHead::Actor(*actor),
            args: args.clone(),
            is_opaque: false,
        })
    }

    /// The bare nominal carrier of an actor-handle type: the same name and
    /// arguments with no handle discriminator.
    #[must_use]
    pub fn actor_handle_nominal(&self) -> Option<ResolvedTy> {
        match self {
            Self::Named {
                head: TypeHead::Actor(actor),
                args,
                ..
            } => Some(ResolvedTy::Named {
                head: TypeHead::Nominal(*actor),
                args: args.clone(),
                is_opaque: false,
            }),
            _ => None,
        }
    }

    /// Return the canonical nominal instance carried by a source record type.
    ///
    /// The checker canonicalizes imported names before its output boundary, so
    /// this method is the only Stage-1 conversion from `ResolvedTy::Named` to
    /// semantic nominal identity. Source-defined builtin records retain their
    /// closed discriminator while selecting their canonical declaration.
    ///
    #[must_use]
    pub fn nominal_instance(&self, defs: &DefTable) -> Option<NominalInstance> {
        match self {
            // The two compiler-owned cursor records. Both are declared in
            // `std/builtins.hew` as ordinary generic records and are reached
            // only through their closed builtin discriminator, so each names
            // its canonical declaration here. Without this arm the cursor is
            // not a checker-resolved named record, `record_fields` refuses it,
            // and SIR reports it as having no semantic value contract.
            Self::Named {
                head: TypeHead::Builtin(BuiltinType::VecIter),
                args,
                ..
            } => Some(NominalInstance {
                nominal: crate::KnownDecl::VecIter.nominal(),
                args: args.clone(),
            }),
            Self::Named {
                head: TypeHead::Builtin(BuiltinType::HashMapIter),
                args,
                ..
            } => Some(NominalInstance {
                nominal: crate::KnownDecl::HashMapIter.nominal(),
                args: args.clone(),
            }),
            Self::Named {
                head: TypeHead::Nominal(nominal),
                args,
                ..
            } => Some(NominalInstance {
                nominal: nominal.id,
                args: args.clone(),
            }),
            // A lifecycle builtin is declared in its owning std module.
            Self::Named {
                head: TypeHead::Builtin(builtin),
                args,
                ..
            } => {
                let _ = builtin.source_owned_path()?;
                Some(NominalInstance {
                    nominal: defs.builtin_declaration(*builtin)?,
                    args: args.clone(),
                })
            }
            _ => None,
        }
    }

    /// The receiver instance a trait impl for this type is registered under,
    /// and the one a receiver of this type dispatches through.
    ///
    /// Builtin and primitive receivers select their identity from the closed
    /// `TypeHead::Builtin(BuiltinType)` discriminator rather than a synthetic
    /// declaration row: a user `type HashMapIter` carries `TypeHead::Nominal`
    /// and stays distinct from `TypeHead::Builtin(BuiltinType::HashMapIter)`.
    /// Returns `None` for shapes that cannot anchor an impl (closures, function
    /// types, type parameters).
    #[must_use]
    pub fn impl_receiver_instance(&self) -> Option<ReceiverInstance> {
        let builtin = |kind: BuiltinType, args: Vec<ResolvedTy>| {
            Some(ReceiverInstance {
                head: TypeHead::Builtin(kind).into(),
                args,
            })
        };
        match self {
            Self::Generator {
                yields, returns, ..
            } => builtin(
                BuiltinType::Generator,
                vec![(**yields).clone(), (**returns).clone()],
            ),
            Self::Named {
                args,
                head: TypeHead::Builtin(kind),
                ..
            } => builtin(*kind, args.clone()),
            Self::Named {
                head: TypeHead::Nominal(head) | TypeHead::Actor(head),
                args,
                ..
            } => Some(ReceiverInstance {
                head: TypeHead::Nominal(*head).into(),
                args: args.clone(),
            }),
            Self::TypeParam { .. } => Some(ReceiverInstance {
                head: ReceiverHead::Any,
                args: vec![self.clone()],
            }),
            Self::Tuple(elements) => Some(ReceiverInstance {
                head: ReceiverHead::Tuple,
                args: elements.clone(),
            }),
            Self::Array(element, length) => Some(ReceiverInstance {
                head: ReceiverHead::Array(*length),
                args: vec![(**element).clone()],
            }),
            Self::I8 => builtin(BuiltinType::I8, Vec::new()),
            Self::I16 => builtin(BuiltinType::I16, Vec::new()),
            Self::I32 => builtin(BuiltinType::I32, Vec::new()),
            Self::I64 => builtin(BuiltinType::I64, Vec::new()),
            Self::U8 => builtin(BuiltinType::U8, Vec::new()),
            Self::U16 => builtin(BuiltinType::U16, Vec::new()),
            Self::U32 => builtin(BuiltinType::U32, Vec::new()),
            Self::U64 => builtin(BuiltinType::U64, Vec::new()),
            Self::Isize => builtin(BuiltinType::Isize, Vec::new()),
            Self::Usize => builtin(BuiltinType::Usize, Vec::new()),
            Self::F32 => builtin(BuiltinType::F32, Vec::new()),
            Self::F64 => builtin(BuiltinType::F64, Vec::new()),
            Self::Bool => builtin(BuiltinType::Bool, Vec::new()),
            Self::Char => builtin(BuiltinType::Char, Vec::new()),
            Self::String => builtin(BuiltinType::String, Vec::new()),
            Self::Bytes => builtin(BuiltinType::Bytes, Vec::new()),
            Self::Duration => builtin(BuiltinType::Duration, Vec::new()),
            Self::Instant => builtin(BuiltinType::Instant, Vec::new()),
            _ => None,
        }
    }

    /// Returns whether this type is a declared actor handle.
    #[must_use]
    pub fn is_actor(&self) -> bool {
        self.head().is_some_and(TypeHead::is_actor)
    }

    /// Returns whether this type carries the checker-stamped builtin identity.
    #[must_use]
    pub fn is_builtin(&self, expected: BuiltinType) -> bool {
        (expected == BuiltinType::Generator && matches!(self, Self::Generator { .. }))
            || self.head().and_then(TypeHead::builtin) == Some(expected)
    }

    /// Yield and return types, independent of retained producer evidence.
    #[must_use]
    pub fn generator_parts(&self) -> Option<(&Self, &Self)> {
        match self {
            Self::Generator {
                yields, returns, ..
            } => Some((yields, returns)),
            Self::Named {
                head: TypeHead::Builtin(BuiltinType::Generator),
                args,
                ..
            } if args.len() == 2 => Some((&args[0], &args[1])),
            _ => None,
        }
    }

    /// Whether this type or any contained component carries a generator handle.
    #[must_use]
    pub fn contains_generator(&self) -> bool {
        if self.generator_parts().is_some() {
            return true;
        }
        match self {
            Self::GenericCallable {
                parameters,
                callable,
            } => {
                callable.contains_generator()
                    || parameters.iter().flat_map(|p| &p.bounds).any(|b| {
                        b.args
                            .iter()
                            .chain(b.assoc_bindings.iter().map(|(_, ty)| ty))
                            .any(Self::contains_generator)
                    })
            }
            Self::Tuple(children) | Self::Named { args: children, .. } => {
                children.iter().any(Self::contains_generator)
            }
            Self::Array(child, _)
            | Self::Slice(child)
            | Self::Task(child)
            | Self::Pointer { pointee: child, .. }
            | Self::Borrow { pointee: child } => child.contains_generator(),
            Self::Function { params, ret, .. } => {
                params.iter().any(|p| p.ty.contains_generator()) || ret.contains_generator()
            }
            Self::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                params.iter().any(|p| p.ty.contains_generator())
                    || ret.contains_generator()
                    || captures.iter().any(Self::contains_generator)
            }
            Self::TraitObject { traits } => traits.iter().any(|b| {
                b.args
                    .iter()
                    .chain(b.assoc_bindings.iter().map(|(_, ty)| ty))
                    .any(Self::contains_generator)
            }),
            _ => false,
        }
    }

    /// Returns whether this type is one of the owning encoding value carriers.
    #[must_use]
    pub fn is_encoding_value(&self) -> bool {
        self.head()
            .and_then(TypeHead::builtin)
            .is_some_and(BuiltinType::is_encoding_value)
    }

    /// Returns `true` for every concrete integer type admitted by the checker.
    /// `Bool` and `Char` are deliberately excluded: `bool` participates in
    /// explicit casts only through the checker-owned bool<->integer rules, and
    /// `char` is not in `coerce.rs`'s numeric matrix.
    #[must_use]
    pub fn is_integer(&self) -> bool {
        matches!(
            self,
            Self::I8
                | Self::I16
                | Self::I32
                | Self::I64
                | Self::U8
                | Self::U16
                | Self::U32
                | Self::U64
                | Self::Isize
                | Self::Usize
        )
    }

    /// Returns `true` when an integer literal pattern can be compared directly
    /// against a match scrutinee of this type.
    ///
    /// This is the checker/HIR/MIR semantic boundary for integer literal-match
    /// admission. Keep all downstream literal-match gates routed through this
    /// predicate so platform-sized integers cannot drift from fixed-width
    /// integers again.
    #[must_use]
    pub fn is_integer_literal_match_scrutinee(&self) -> bool {
        self.is_integer()
    }

    /// Returns `true` for the concrete floating-point types admitted by the
    /// checker numeric matrix.
    #[must_use]
    pub fn is_float(&self) -> bool {
        matches!(self, Self::F32 | Self::F64)
    }

    /// Returns `true` for integer or floating-point types. Mirrors
    /// [`Ty::is_numeric`] after checker-boundary conversion.
    #[must_use]
    pub fn is_numeric(&self) -> bool {
        self.is_integer() || self.is_float()
    }

    /// Returns `true` for signed integer types, including platform-sized
    /// `isize`.
    #[must_use]
    pub fn is_signed_integer(&self) -> bool {
        matches!(
            self,
            Self::I8 | Self::I16 | Self::I32 | Self::I64 | Self::Isize
        )
    }

    /// Returns `true` for unsigned integer types, including platform-sized
    /// `usize`.
    #[must_use]
    pub fn is_unsigned_integer(&self) -> bool {
        matches!(
            self,
            Self::U8 | Self::U16 | Self::U32 | Self::U64 | Self::Usize
        )
    }

    /// Checker-authoritative explicit `as` cast matrix after conversion to
    /// `ResolvedTy`.
    ///
    /// Delegates to [`ExplicitCastClass::can_cast`], the single shared
    /// authority also used by `compiler/hew-types/src/check/coerce.rs::cast_is_valid`:
    /// numeric <-> numeric, `bool` <-> integer, and `char` -> wide integer
    /// (`i32`, `i64`, `u32`, `u64`, `isize`, `usize`). Everything else stays
    /// fail-closed at HIR/MIR/codegen boundaries.
    #[must_use]
    pub fn can_explicitly_numeric_cast_to(&self, target: &Self) -> bool {
        ExplicitCastClass::can_cast(
            ExplicitCastClass::of_resolved_ty(self),
            ExplicitCastClass::of_resolved_ty(target),
        )
    }

    /// Whether the IR may cast this type to `target`: every source cast, and
    /// the text renderer's read of an `instant` as its nanoseconds, which no
    /// source cast can write.
    #[must_use]
    pub fn can_lower_cast_to(&self, target: &Self) -> bool {
        matches!((self, target), (Self::Instant, Self::I64))
            || self.can_explicitly_numeric_cast_to(target)
    }

    /// Whether a checker-selected common numeric type may normalize this value
    /// implicitly at a downstream HIR/MIR join boundary.
    ///
    /// This is deliberately narrower than an explicit `as` cast: fixed-width
    /// integers must keep signedness and may only widen, platform-sized
    /// integers combine only with their exact own type, floats may only widen,
    /// and an integer may normalize to a concrete float selected by the
    /// checker. Keeping this authority on `ResolvedTy` lets HIR verification
    /// and MIR emission agree without inferring semantics from storage widths.
    #[must_use]
    pub fn can_implicitly_numeric_normalize_to(&self, target: &Self) -> bool {
        fn fixed_width(ty: &ResolvedTy) -> Option<u8> {
            match ty {
                ResolvedTy::I8 | ResolvedTy::U8 => Some(8),
                ResolvedTy::I16 | ResolvedTy::U16 => Some(16),
                ResolvedTy::I32 | ResolvedTy::U32 => Some(32),
                ResolvedTy::I64 | ResolvedTy::U64 => Some(64),
                _ => None,
            }
        }

        if self == target {
            return self.is_numeric();
        }
        if matches!(self, Self::Isize | Self::Usize) || matches!(target, Self::Isize | Self::Usize)
        {
            return false;
        }
        if self.is_integer() && target.is_float() {
            return true;
        }
        if self.is_float() && target.is_float() {
            return matches!((self, target), (Self::F32, Self::F64));
        }
        if !(self.is_integer() && target.is_integer())
            || self.is_signed_integer() != target.is_signed_integer()
        {
            return false;
        }
        matches!((fixed_width(self), fixed_width(target)), (Some(from), Some(to)) if from <= to)
    }

    /// Whether two resolved types denote the same ownership-bearing storage.
    /// Exact equality remains authoritative for user and opaque nominals. A
    /// compiler builtin may retain different presentation names across source
    /// boundaries, so its discriminator and recursively congruent arguments
    /// provide the stable identity in that case.
    #[must_use]
    pub fn is_storage_congruent_with(&self, other: &Self) -> bool {
        if self == other {
            return true;
        }
        match (self, other) {
            (
                Self::Named {
                    args: left_args,
                    head: crate::TypeHead::Builtin(left_builtin),
                    is_opaque: false,
                    ..
                },
                Self::Named {
                    args: right_args,
                    head: crate::TypeHead::Builtin(right_builtin),
                    is_opaque: false,
                    ..
                },
            ) => {
                left_builtin == right_builtin
                    && left_args.len() == right_args.len()
                    && left_args
                        .iter()
                        .zip(right_args)
                        .all(|(left, right)| left.is_storage_congruent_with(right))
            }
            (Self::Tuple(left), Self::Tuple(right)) => {
                left.len() == right.len()
                    && left
                        .iter()
                        .zip(right)
                        .all(|(left, right)| left.is_storage_congruent_with(right))
            }
            (Self::Array(left, left_size), Self::Array(right, right_size)) => {
                left_size == right_size && left.is_storage_congruent_with(right)
            }
            (Self::Slice(left), Self::Slice(right))
            | (Self::Task(left), Self::Task(right))
            | (Self::Borrow { pointee: left }, Self::Borrow { pointee: right }) => {
                left.is_storage_congruent_with(right)
            }
            (
                Self::Pointer {
                    is_mutable: left_mutable,
                    pointee: left,
                },
                Self::Pointer {
                    is_mutable: right_mutable,
                    pointee: right,
                },
            ) => left_mutable == right_mutable && left.is_storage_congruent_with(right),
            (
                Self::Function {
                    params: left_params,
                    ret: left_ret,
                    capabilities: left_capabilities,
                },
                Self::Function {
                    params: right_params,
                    ret: right_ret,
                    capabilities: right_capabilities,
                },
            ) => {
                left_capabilities == right_capabilities
                    && left_params.len() == right_params.len()
                    && left_params.iter().zip(right_params).all(|(left, right)| {
                        left.ownership == right.ownership
                            && left.ty.is_storage_congruent_with(&right.ty)
                    })
                    && left_ret.is_storage_congruent_with(right_ret)
            }
            _ => false,
        }
    }

    /// Convert a checker-internal [`Ty`] into a boundary [`ResolvedTy`].
    ///
    /// This is the **single authorized conversion** from `Ty` to
    /// `ResolvedTy`. It fails closed on any leaked checker-internal state:
    ///
    /// - `Ty::Var` → [`BoundaryError::UnresolvedInference`]
    /// - `Ty::Error` → [`BoundaryError::TaintedError`]
    /// - `Ty::IntLiteral` / `Ty::FloatLiteral` →
    ///   [`BoundaryError::UnmaterializedLiteral`]
    ///
    /// Callers are expected to have run
    /// [`Ty::materialize_literal_defaults`] before converting; the
    /// converter deliberately does not silently default, because the
    /// existing boundary pass is authoritative on where literal defaults
    /// are chosen.
    ///
    /// # Errors
    ///
    /// Returns [`BoundaryError`] on the first checker-internal state
    /// encountered in a recursive descent: an unresolved inference
    /// variable, an `Ty::Error` placeholder, or an unmaterialized numeric
    /// literal. The carried data identifies the innermost offender.
    #[allow(
        clippy::too_many_lines,
        reason = "single exhaustive `Ty` -> `ResolvedTy` boundary conversion; \
                  every arm is a fail-closed mapping and splitting would scatter \
                  the total match across helpers"
    )]
    pub fn from_ty(ty: &Ty) -> Result<Self, BoundaryError> {
        match ty {
            Ty::Generator {
                yields,
                returns,
                producers,
            } => Ok(Self::Generator {
                yields: Box::new(Self::from_ty(yields)?),
                returns: Box::new(Self::from_ty(returns)?),
                producers: producers
                    .iter()
                    .map(|producer| {
                        Ok(crate::ty::GeneratorProducer {
                            body: producer.body.clone(),
                            arguments: producer
                                .arguments
                                .iter()
                                .map(|(parameter, ty)| Ok((*parameter, Self::from_ty(ty)?)))
                                .collect::<Result<_, BoundaryError>>()?,
                        })
                    })
                    .collect::<Result<_, BoundaryError>>()?,
            }),
            Ty::GenericCallable {
                parameters,
                callable,
            } => Ok(Self::GenericCallable {
                parameters: parameters
                    .iter()
                    .map(|parameter| {
                        Ok(crate::CallableTypeParameter {
                            parameter: parameter.parameter,
                            bounds: parameter
                                .bounds
                                .iter()
                                .map(Self::convert_trait_bound)
                                .collect::<Result<_, _>>()?,
                        })
                    })
                    .collect::<Result<_, BoundaryError>>()?,
                callable: Box::new(Self::from_ty(callable)?),
            }),
            Ty::I8 => Ok(ResolvedTy::I8),
            Ty::I16 => Ok(ResolvedTy::I16),
            Ty::I32 => Ok(ResolvedTy::I32),
            Ty::I64 => Ok(ResolvedTy::I64),
            Ty::U8 => Ok(ResolvedTy::U8),
            Ty::U16 => Ok(ResolvedTy::U16),
            Ty::U32 => Ok(ResolvedTy::U32),
            Ty::U64 => Ok(ResolvedTy::U64),
            Ty::Isize => Ok(ResolvedTy::Isize),
            Ty::Usize => Ok(ResolvedTy::Usize),
            Ty::F32 => Ok(ResolvedTy::F32),
            Ty::F64 => Ok(ResolvedTy::F64),
            Ty::Bool => Ok(ResolvedTy::Bool),
            Ty::Char => Ok(ResolvedTy::Char),
            Ty::String => Ok(ResolvedTy::String),
            Ty::Bytes => Ok(ResolvedTy::Bytes),
            Ty::CancellationToken => Ok(ResolvedTy::CancellationToken),
            Ty::Duration => Ok(ResolvedTy::Duration),
            Ty::Unit => Ok(ResolvedTy::Unit),
            Ty::Never => Ok(ResolvedTy::Never),
            Ty::IntLiteral { .. } => Err(BoundaryError::UnmaterializedLiteral { is_integer: true }),
            Ty::FloatLiteral(_) => Err(BoundaryError::UnmaterializedLiteral { is_integer: false }),
            Ty::Var(var) => Err(BoundaryError::UnresolvedInference { var: *var }),
            Ty::Error => Err(BoundaryError::TaintedError),
            Ty::Tuple(elems) => Ok(ResolvedTy::Tuple(Self::convert_vec(elems)?)),
            Ty::Array(elem, size) => Ok(ResolvedTy::Array(Box::new(Self::from_ty(elem)?), *size)),
            Ty::Slice(elem) => Ok(ResolvedTy::Slice(Box::new(Self::from_ty(elem)?))),
            Ty::Named {
                head: TypeHead::Builtin(BuiltinType::CancellationToken),
                args,
            } if args.is_empty() => Ok(ResolvedTy::CancellationToken),
            Ty::Named {
                head: TypeHead::Builtin(BuiltinType::Instant),
                args,
            } if args.is_empty() => Ok(ResolvedTy::Instant),
            // A bare, non-builtin `Named` whose name is a declared generic
            // parameter of the enclosing item is the abstract-parameter form.
            // The unscoped `from_ty` passes an empty scope, so it
            // never reaches this branch and its behaviour is unchanged.
            Ty::Named {
                head: TypeHead::Param(param),
                args,
            } if args.is_empty() => Ok(ResolvedTy::TypeParam { name: *param }),
            Ty::Named { head, args } => Ok(ResolvedTy::Named {
                head: *head,
                args: Self::convert_vec(args)?,
                // The checker's `Ty::Named` carries no opacity discriminator;
                // opacity is stamped downstream by `hew-hir::lower::lower_type`
                // from the opaque-type-decl set. A `ResolvedTy` produced from a
                // checker `Ty` is never the actor-state-field carrier, so
                // `false` here is correct and behaviour-preserving.
                is_opaque: false,
            }),
            // A named function used as a value has no environment: lowering
            // sees the function item it always saw.
            Ty::Function {
                capabilities,
                params,
                ret,
            }
            | Ty::Closure {
                capabilities,
                params,
                ret,
                identity: crate::ty::EffectBody::Declaration(_),
                ..
            } => Ok(ResolvedTy::Function {
                capabilities: *capabilities,
                params: Self::convert_parameters(params)?,
                ret: Box::new(Self::from_ty(ret)?),
            }),
            Ty::Closure {
                capabilities,
                params,
                ret,
                captures,
                ..
            } => Ok(ResolvedTy::Closure {
                capabilities: *capabilities,
                params: Self::convert_parameters(params)?,
                ret: Box::new(Self::from_ty(ret)?),
                captures: Self::convert_vec(captures)?,
            }),
            Ty::Pointer {
                is_mutable,
                pointee,
            } => Ok(ResolvedTy::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(Self::from_ty(pointee)?),
            }),
            Ty::Borrow { pointee } => Ok(ResolvedTy::Borrow {
                pointee: Box::new(Self::from_ty(pointee)?),
            }),
            Ty::TraitObject { traits } => Ok(ResolvedTy::TraitObject {
                traits: traits
                    .iter()
                    .map(Self::convert_trait_bound)
                    .collect::<Result<Vec<_>, _>>()?,
            }),
            Ty::Task(inner) => Ok(ResolvedTy::Task(Box::new(Self::from_ty(inner)?))),
            Ty::AssocType {
                trait_name,
                assoc_name,
                ..
            } => Err(BoundaryError::UnresolvedAssocProjection {
                trait_name: trait_name.to_string(),
                assoc_name: assoc_name.to_string(),
            }),
        }
    }

    fn convert_parameters(
        parameters: &[crate::CallableParameter<Ty>],
    ) -> Result<Vec<crate::CallableParameter<Self>>, BoundaryError> {
        parameters
            .iter()
            .map(|parameter| {
                Ok(crate::CallableParameter {
                    ty: Self::from_ty(&parameter.ty)?,
                    ownership: parameter.ownership,
                })
            })
            .collect()
    }

    fn convert_vec(tys: &[Ty]) -> Result<Vec<ResolvedTy>, BoundaryError> {
        tys.iter().map(Self::from_ty).collect()
    }

    fn convert_trait_bound(bound: &TraitObjectBound) -> Result<ResolvedTraitBound, BoundaryError> {
        Ok(ResolvedTraitBound {
            trait_name: bound.trait_name.clone(),
            trait_id: bound.trait_id,
            args: Self::convert_vec(&bound.args)?,
            assoc_bindings: bound
                .assoc_bindings
                .iter()
                .map(|(name, ty)| Ok((name.clone(), Self::from_ty(ty)?)))
                .collect::<Result<Vec<_>, BoundaryError>>()?,
        })
    }

    /// Lift a `ResolvedTy` back to a `Ty` for contexts that still consume
    /// the internal form. It is structurally total because
    /// `ResolvedTy` has strictly fewer variants than `Ty`.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "one conversion match covers every resolved type"
    )]
    pub fn to_ty(&self) -> Ty {
        match self {
            Self::GenericCallable {
                parameters,
                callable,
            } => Ty::GenericCallable {
                parameters: parameters
                    .iter()
                    .map(|parameter| crate::CallableTypeParameter {
                        parameter: parameter.parameter,
                        bounds: parameter
                            .bounds
                            .iter()
                            .map(|bound| TraitObjectBound {
                                trait_name: bound.trait_name.clone(),
                                trait_id: bound.trait_id,
                                args: bound.args.iter().map(Self::to_ty).collect(),
                                assoc_bindings: bound
                                    .assoc_bindings
                                    .iter()
                                    .map(|(name, ty)| (name.clone(), ty.to_ty()))
                                    .collect(),
                            })
                            .collect(),
                    })
                    .collect(),
                callable: Box::new(callable.to_ty()),
            },
            ResolvedTy::I8 => Ty::I8,
            ResolvedTy::I16 => Ty::I16,
            ResolvedTy::I32 => Ty::I32,
            ResolvedTy::I64 => Ty::I64,
            ResolvedTy::U8 => Ty::U8,
            ResolvedTy::U16 => Ty::U16,
            ResolvedTy::U32 => Ty::U32,
            ResolvedTy::U64 => Ty::U64,
            ResolvedTy::Isize => Ty::Isize,
            ResolvedTy::Usize => Ty::Usize,
            ResolvedTy::F32 => Ty::F32,
            ResolvedTy::F64 => Ty::F64,
            ResolvedTy::Bool => Ty::Bool,
            ResolvedTy::Char => Ty::Char,
            ResolvedTy::String => Ty::String,
            ResolvedTy::Bytes => Ty::Bytes,
            ResolvedTy::CancellationToken => Ty::CancellationToken,
            ResolvedTy::Duration => Ty::Duration,
            ResolvedTy::Instant => Ty::instant(),
            ResolvedTy::Unit => Ty::Unit,
            ResolvedTy::Never => Ty::Never,
            ResolvedTy::Tuple(elems) => Ty::Tuple(elems.iter().map(Self::to_ty).collect()),
            ResolvedTy::Array(elem, size) => Ty::Array(Box::new(elem.to_ty()), *size),
            ResolvedTy::Slice(elem) => Ty::Slice(Box::new(elem.to_ty())),
            ResolvedTy::Generator {
                yields,
                returns,
                producers,
            } => Ty::Generator {
                yields: Box::new(yields.to_ty()),
                returns: Box::new(returns.to_ty()),
                producers: producers
                    .iter()
                    .map(|producer| producer.map(Self::to_ty))
                    .collect(),
            },
            ResolvedTy::Named {
                head,
                args,
                // `Ty::Named` carries no opacity discriminator; opacity is a
                // HIR-resolution fact that does not round-trip back into the
                // checker type. Dropped here intentionally.
                is_opaque: _,
            } => Ty::Named {
                head: *head,
                args: args.iter().map(Self::to_ty).collect(),
            },
            // A resolved closure no longer names the literal it came from, so
            // its checker-facing type is the erased function type.
            ResolvedTy::Function {
                capabilities,
                params,
                ret,
            }
            | ResolvedTy::Closure {
                capabilities,
                params,
                ret,
                ..
            } => Ty::Function {
                capabilities: *capabilities,
                params: params
                    .iter()
                    .map(|parameter| parameter.map(Self::to_ty))
                    .collect(),
                ret: Box::new(ret.to_ty()),
            },
            ResolvedTy::Pointer {
                is_mutable,
                pointee,
            } => Ty::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(pointee.to_ty()),
            },
            ResolvedTy::Borrow { pointee } => Ty::Borrow {
                pointee: Box::new(pointee.to_ty()),
            },
            ResolvedTy::TraitObject { traits } => Ty::TraitObject {
                traits: traits
                    .iter()
                    .map(|bound| TraitObjectBound {
                        trait_name: bound.trait_name.clone(),
                        trait_id: bound.trait_id,
                        args: bound.args.iter().map(Self::to_ty).collect(),
                        assoc_bindings: bound
                            .assoc_bindings
                            .iter()
                            .map(|(name, ty)| (name.clone(), ty.to_ty()))
                            .collect(),
                    })
                    .collect(),
            },
            ResolvedTy::Task(inner) => Ty::Task(Box::new(inner.to_ty())),
            // The abstract parameter lifts back to its canonical checker-side
            // carrier — a bare, non-builtin `Named` with no arguments. This is
            // the same shape the type param had before `from_ty_with_type_params`
            // recognized it, so the round-trip is lossless within the declared
            // type-parameter scope.
            ResolvedTy::TypeParam { name } => Ty::param(*name),
        }
    }

    /// Construct a named type from its checked head and type arguments.
    #[must_use]
    pub fn named_head(head: TypeHead, args: Vec<ResolvedTy>) -> Self {
        Self::Named {
            head,
            args,
            is_opaque: false,
        }
    }

    /// Construct a `Named` for a known builtin. Use this in production code
    /// when the call site holds an actual [`BuiltinType`] — it prevents
    /// "I'll just pass `None`" sites that would silently fall onto the
    /// user-record branch of every downstream discriminator.
    #[must_use]
    pub fn named_builtin(kind: BuiltinType, args: Vec<ResolvedTy>) -> Self {
        Self::named_head(TypeHead::Builtin(kind), args)
    }

    /// Construct a `Named` for a declared nominal.
    #[must_use]
    pub fn named_user(nominal: crate::NominalHead, args: Vec<ResolvedTy>) -> Self {
        Self::named_head(TypeHead::Nominal(nominal), args)
    }

    /// Construct a `Named` for a checked `#[opaque]` runtime-handle declaration
    /// (for example, `PeerSession`), carrying its ABI/layout annotation.
    #[must_use]
    pub fn named_opaque(nominal: crate::NominalHead, args: Vec<ResolvedTy>) -> Self {
        ResolvedTy::Named {
            head: TypeHead::Nominal(nominal),
            args,
            is_opaque: true,
        }
    }

    /// The head of a named type.
    #[must_use]
    pub fn head(&self) -> Option<TypeHead> {
        match self {
            Self::Named { head, .. } => Some(*head),
            _ => None,
        }
    }

    /// A declared nominal minted in this thread's fixture table.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn named_for_test(path: &str, args: Vec<ResolvedTy>) -> Self {
        let args_ty = args.iter().map(ResolvedTy::to_ty).collect();
        match Ty::named_for_test(path, args_ty) {
            Ty::Named { head, .. } => ResolvedTy::Named {
                head,
                args,
                is_opaque: false,
            },
            primitive => ResolvedTy::from_ty(&primitive).expect("a primitive resolves"),
        }
    }

    /// A user declaration at `path` in this thread's fixture table, even
    /// when its spelling matches a builtin's.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn user_for_test(path: &str, args: Vec<ResolvedTy>) -> Self {
        ResolvedTy::named_user(
            crate::NominalHead::new(crate::NominalId::for_test(path), path),
            args,
        )
    }

    /// An opaque declared nominal minted in this thread's fixture table.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn opaque_for_test(path: &str, args: Vec<ResolvedTy>) -> Self {
        ResolvedTy::named_opaque(
            crate::NominalHead::new(crate::NominalId::for_test(path), path),
            args,
        )
    }

    /// The handle type of a fixture actor.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn actor_for_test(path: &str, args: Vec<ResolvedTy>) -> Self {
        ResolvedTy::Named {
            head: TypeHead::Actor(crate::NominalHead::new(
                crate::NominalId::for_test(path),
                path,
            )),
            args,
            is_opaque: false,
        }
    }

    /// The generic binder spelled `spelling`, in the named carrier.
    #[must_use]
    pub fn param(parameter: crate::ParamHead) -> Self {
        ResolvedTy::Named {
            head: TypeHead::param(parameter),
            args: Vec::new(),
            is_opaque: false,
        }
    }

    /// User-facing display wrapper that mirrors [`Ty::user_facing`]: numeric
    /// types render with their explicit-width spellings (`i64`, `f64`, etc.).
    /// Rendering a `ResolvedTy` never exposes the unrepresentable states
    /// (they don't exist), so callers can consume this output directly without
    /// post-filtering.
    #[must_use]
    pub fn user_facing(&self) -> UserFacingResolvedTy<'_> {
        UserFacingResolvedTy(self)
    }
}

/// Shared explicit `as`-cast endpoint classification for both checker [`Ty`]
/// and boundary [`ResolvedTy`].
///
/// Projecting both representations into this closed carrier guarantees that
/// `check::coerce::cast_is_valid` and
/// [`ResolvedTy::can_explicitly_numeric_cast_to`] enforce one identical matrix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ExplicitCastClass {
    /// Narrow concrete integer (`i8`, `i16`, `u8`, `u16`) or an unmaterialized
    /// integer literal: valid numeric and `bool` cast partner, not a `char`
    /// target.
    NarrowOrOpenInteger,
    /// Wide concrete integer (`i32`, `i64`, `u32`, `u64`, `isize`, `usize`):
    /// valid numeric cast endpoint, `bool` cast partner, and `char` cast target.
    WideInteger,
    /// Concrete or unmaterialized floating-point type.
    Float,
    /// Boolean (`bool`).
    Bool,
    /// Unicode scalar value (`char`).
    Char,
}

impl ExplicitCastClass {
    const fn is_integer(self) -> bool {
        matches!(self, Self::NarrowOrOpenInteger | Self::WideInteger)
    }

    const fn is_numeric(self) -> bool {
        self.is_integer() || matches!(self, Self::Float)
    }

    #[must_use]
    pub(crate) const fn of_resolved_ty(ty: &ResolvedTy) -> Option<Self> {
        match ty {
            ResolvedTy::I8 | ResolvedTy::I16 | ResolvedTy::U8 | ResolvedTy::U16 => {
                Some(Self::NarrowOrOpenInteger)
            }
            ResolvedTy::I32
            | ResolvedTy::I64
            | ResolvedTy::U32
            | ResolvedTy::U64
            | ResolvedTy::Isize
            | ResolvedTy::Usize => Some(Self::WideInteger),
            ResolvedTy::F32 | ResolvedTy::F64 => Some(Self::Float),
            ResolvedTy::Bool => Some(Self::Bool),
            ResolvedTy::Char => Some(Self::Char),
            _ => None,
        }
    }

    #[must_use]
    pub(crate) const fn of_ty(ty: &Ty) -> Option<Self> {
        match ty {
            Ty::I8 | Ty::I16 | Ty::U8 | Ty::U16 | Ty::IntLiteral { .. } => {
                Some(Self::NarrowOrOpenInteger)
            }
            Ty::I32 | Ty::I64 | Ty::U32 | Ty::U64 | Ty::Isize | Ty::Usize => {
                Some(Self::WideInteger)
            }
            Ty::F32 | Ty::F64 | Ty::FloatLiteral(_) => Some(Self::Float),
            Ty::Bool => Some(Self::Bool),
            Ty::Char => Some(Self::Char),
            _ => None,
        }
    }

    /// Single authoritative explicit `as`-cast validity predicate:
    /// - numeric <-> numeric
    /// - `bool` <-> integer
    /// - `char` -> wide integer (`i32`, `i64`, `u32`, `u64`, `isize`, `usize`)
    ///
    /// The reverse (`<integer> as char`) is deliberately rejected because not
    /// every integer is a valid Unicode scalar value.
    #[must_use]
    pub(crate) const fn can_cast(actual: Option<Self>, target: Option<Self>) -> bool {
        let (Some(actual), Some(target)) = (actual, target) else {
            return false;
        };
        (actual.is_numeric() && target.is_numeric())
            || (matches!(actual, Self::Bool) && target.is_integer())
            || (actual.is_integer() && matches!(target, Self::Bool))
            || (matches!(actual, Self::Char) && matches!(target, Self::WideInteger))
    }
}

/// User-facing display wrapper for [`ResolvedTy`].
#[derive(Debug)]
pub struct UserFacingResolvedTy<'a>(&'a ResolvedTy);

impl fmt::Display for ResolvedTy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // Delegate to Ty's established formatting so rendered output
        // matches existing consumer expectations byte-for-byte.
        self.to_ty().fmt(f)
    }
}

impl fmt::Display for UserFacingResolvedTy<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.to_ty().user_facing().fmt(f)
    }
}

// ── Symbol-key mangling ──────────────────────────────────────────────────────
//
// When two `impl Trait for Wrapper<i64>` and `impl Trait for Wrapper<string>`
// blocks coexist, their methods are registered and looked up under the bare
// key `"Wrapper::method"` the second registration would clobber the first,
// and codegen would emit two LLVM functions with the same name. So for
// concrete specialized impls
// (no generic type params on the impl, non-empty target type args), use a
// mangled self-type name that embeds the concrete args — e.g. `"Wrapper$$i64"`
// — so `"Wrapper$$i64::describe"` and `"Wrapper$$string::describe"` are
// distinct throughout the checker–HIR–MIR–codegen pipeline.
//
// The mangle format matches `hew-hir::monomorph::mangle` for
// `SymbolClass::Function`: `"{origin}$$" + args joined by "$"`, where each
// arg is rendered via the `$`-token scheme implemented below. The shared
// segment encoder also serves HIR monomorphization, with an explicit mode for
// its total TypeParam probe-key encoding.
//
// Scope: only concrete specialized impls ever produce mangled keys here.
// Generic impls (`impl<T> Trait for Wrapper<T>`) and impls with no target type
// args keep the bare name as before. This change is strictly additive on the
// checker side: when the mangled key is absent from `fn_sigs` (e.g. an
// unresolved or complex type arg), we fall back to the bare key so existing
// behaviour is preserved.

/// Substitute free source binders by identity, preserving nested quantifiers.
/// Unbound parameters remain abstract until their enclosing instance supplies them.
#[expect(
    clippy::too_many_lines,
    reason = "the shared binder substitution covers every structural type"
)]
#[must_use]
pub fn substitute_type_params(
    ty: &ResolvedTy,
    params: &[crate::ParamHead],
    args: &[ResolvedTy],
) -> ResolvedTy {
    // A declaration's own parameter reaches here spelled either as an abstract
    // `TypeParam` or, when the declaration was resolved without a type-parameter
    // scope, as a zero-argument user `Named`. Both are the same parameter.
    let parameter_name = match ty {
        ResolvedTy::TypeParam { name } => Some(name),
        ResolvedTy::Named {
            head: crate::TypeHead::Param(param),
            args,
            ..
        } if args.is_empty() => Some(param),
        _ => None,
    };
    if let Some(index) =
        parameter_name.and_then(|name| params.iter().position(|param| param == name))
    {
        if let Some(argument) = args.get(index) {
            return argument.clone();
        }
    }
    match ty {
        ResolvedTy::GenericCallable {
            parameters,
            callable,
        } => {
            let outer: Vec<_> = params
                .iter()
                .zip(args)
                .filter(|(parameter, _)| {
                    !parameters
                        .iter()
                        .any(|bound| bound.parameter == **parameter)
                })
                .collect();
            let outer_params: Vec<_> = outer.iter().map(|(parameter, _)| **parameter).collect();
            let outer_args: Vec<_> = outer
                .iter()
                .map(|(_, argument)| (*argument).clone())
                .collect();
            ResolvedTy::GenericCallable {
                parameters: parameters
                    .iter()
                    .map(|parameter| crate::CallableTypeParameter {
                        parameter: parameter.parameter,
                        bounds: parameter
                            .bounds
                            .iter()
                            .map(|bound| crate::ResolvedTraitBound {
                                trait_id: bound.trait_id,
                                trait_name: bound.trait_name.clone(),
                                args: bound
                                    .args
                                    .iter()
                                    .map(|ty| {
                                        substitute_type_params(ty, &outer_params, &outer_args)
                                    })
                                    .collect(),
                                assoc_bindings: bound
                                    .assoc_bindings
                                    .iter()
                                    .map(|(name, ty)| {
                                        (
                                            name.clone(),
                                            substitute_type_params(ty, &outer_params, &outer_args),
                                        )
                                    })
                                    .collect(),
                            })
                            .collect(),
                    })
                    .collect(),
                callable: Box::new(substitute_type_params(callable, &outer_params, &outer_args)),
            }
        }
        ResolvedTy::Generator {
            yields,
            returns,
            producers,
        } => ResolvedTy::Generator {
            yields: Box::new(substitute_type_params(yields, params, args)),
            returns: Box::new(substitute_type_params(returns, params, args)),
            producers: producers
                .iter()
                .map(|producer| producer.map(|ty| substitute_type_params(ty, params, args)))
                .collect(),
        },
        ResolvedTy::Tuple(elements) => ResolvedTy::Tuple(
            elements
                .iter()
                .map(|element| substitute_type_params(element, params, args))
                .collect(),
        ),
        ResolvedTy::Array(element, len) => ResolvedTy::Array(
            Box::new(substitute_type_params(element, params, args)),
            *len,
        ),
        ResolvedTy::Slice(element) => {
            ResolvedTy::Slice(Box::new(substitute_type_params(element, params, args)))
        }
        ResolvedTy::Named {
            head,
            args: named_args,
            is_opaque,
        } => ResolvedTy::Named {
            head: *head,
            args: named_args
                .iter()
                .map(|arg| substitute_type_params(arg, params, args))
                .collect(),
            is_opaque: *is_opaque,
        },
        ResolvedTy::Function {
            capabilities,
            params: callable_params,
            ret,
        } => ResolvedTy::Function {
            capabilities: *capabilities,
            params: callable_params
                .iter()
                .map(|param| param.map(|ty| substitute_type_params(ty, params, args)))
                .collect(),
            ret: Box::new(substitute_type_params(ret, params, args)),
        },
        ResolvedTy::Closure {
            capabilities,
            params: callable_params,
            ret,
            captures,
        } => ResolvedTy::Closure {
            capabilities: *capabilities,
            params: callable_params
                .iter()
                .map(|param| param.map(|ty| substitute_type_params(ty, params, args)))
                .collect(),
            ret: Box::new(substitute_type_params(ret, params, args)),
            captures: captures
                .iter()
                .map(|capture| substitute_type_params(capture, params, args))
                .collect(),
        },
        ResolvedTy::Pointer {
            is_mutable,
            pointee,
        } => ResolvedTy::Pointer {
            is_mutable: *is_mutable,
            pointee: Box::new(substitute_type_params(pointee, params, args)),
        },
        ResolvedTy::Borrow { pointee } => ResolvedTy::Borrow {
            pointee: Box::new(substitute_type_params(pointee, params, args)),
        },
        ResolvedTy::Task(inner) => {
            ResolvedTy::Task(Box::new(substitute_type_params(inner, params, args)))
        }
        ResolvedTy::TraitObject { traits } => ResolvedTy::TraitObject {
            traits: traits
                .iter()
                .map(|bound| crate::ResolvedTraitBound {
                    trait_name: bound.trait_name.clone(),
                    trait_id: bound.trait_id,
                    args: bound
                        .args
                        .iter()
                        .map(|ty| substitute_type_params(ty, params, args))
                        .collect(),
                    assoc_bindings: bound
                        .assoc_bindings
                        .iter()
                        .map(|(name, ty)| (name.clone(), substitute_type_params(ty, params, args)))
                        .collect(),
                })
                .collect(),
        },
        other => other.clone(),
    }
}

/// Selects how the shared segment encoder handles an abstract type parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeParamMangle {
    /// Emit HIR's total speculative-probe encoding: `typeparam$x{name}$g`.
    Concrete,
    /// Return `None` so checker lookups retain their bare-key fallback.
    BareKeyFallback,
}

/// Render a single [`ResolvedTy`] as the canonical mangle segment.
///
/// Scalar keywords (`i64`, `string`, …); `Named` as `name$l a1 $c a2 $g`
/// (`::`/`.` name qualifiers → `$m`, argument list omitted entirely when
/// empty); structural compounds (`Tuple`/`Array`/`Slice`/`Function`/
/// `Closure`/`Pointer`/`Borrow`/`TraitObject`/`Task`) as `head$x...$g` with
/// `$c` list separators and `$r` marking a function/closure return.
///
/// [`TypeParamMangle::Concrete`] makes this total and preserves HIR's
/// `typeparam$x{name}$g` probe-key output. [`TypeParamMangle::BareKeyFallback`]
/// returns `None` for a `TypeParam` anywhere in the shape, allowing checker
/// callers to retain the bare lookup key.
#[must_use]
#[expect(
    clippy::too_many_lines,
    reason = "one canonical encoder covers every resolved type"
)]
pub fn mangle_resolved_ty_segment(
    ty: &ResolvedTy,
    type_param_mode: TypeParamMangle,
) -> Option<String> {
    match ty {
        ResolvedTy::Generator {
            yields,
            returns,
            producers,
        } => {
            let mut origins = Vec::new();
            for producer in producers {
                let identity = match &producer.body {
                    crate::ty::EffectBody::Generator(id) => format!("f{}", id.index_u32()),
                    crate::ty::EffectBody::GeneratorBlock(site) => {
                        format!("b{}i{}i{}", site.module_idx, site.start, site.end)
                    }
                    _ => return None,
                };
                let args = producer
                    .arguments
                    .iter()
                    .map(|(_, ty)| mangle_resolved_ty_segment(ty, type_param_mode))
                    .collect::<Option<Vec<_>>>()?;
                origins.push(format!("{identity}x{}g", args.join("c")));
            }
            Some(format!(
                "gen$x{}$c{}$p{}$g",
                mangle_resolved_ty_segment(yields, type_param_mode)?,
                mangle_resolved_ty_segment(returns, type_param_mode)?,
                origins.join("c")
            ))
        }
        ResolvedTy::GenericCallable {
            parameters,
            callable,
        } => {
            if type_param_mode == TypeParamMangle::BareKeyFallback
                && ty.to_ty().has_type_parameters()
            {
                return None;
            }
            let binders = parameters
                .iter()
                .map(|parameter| {
                    let id = parameter.parameter.id;
                    match id.owner {
                        crate::ParamOwner::Declaration(def) => {
                            format!("{}i{}", def.index_u32(), id.index)
                        }
                        crate::ParamOwner::Builtin(builtin) => {
                            format!("b{}i{}", builtin as u32, id.index)
                        }
                    }
                })
                .collect::<Vec<_>>()
                .join("c");
            Some(format!(
                "fn$q{binders}$x{}$g",
                mangle_resolved_ty_segment(callable, TypeParamMangle::Concrete)?
            ))
        }
        ResolvedTy::I8 => Some("i8".to_string()),
        ResolvedTy::I16 => Some("i16".to_string()),
        ResolvedTy::I32 => Some("i32".to_string()),
        ResolvedTy::I64 => Some("i64".to_string()),
        ResolvedTy::U8 => Some("u8".to_string()),
        ResolvedTy::U16 => Some("u16".to_string()),
        ResolvedTy::U32 => Some("u32".to_string()),
        ResolvedTy::U64 => Some("u64".to_string()),
        ResolvedTy::Isize => Some("isize".to_string()),
        ResolvedTy::Usize => Some("usize".to_string()),
        ResolvedTy::F32 => Some("f32".to_string()),
        ResolvedTy::F64 => Some("f64".to_string()),
        ResolvedTy::Bool => Some("bool".to_string()),
        ResolvedTy::Char => Some("char".to_string()),
        ResolvedTy::String => Some("string".to_string()),
        ResolvedTy::Bytes => Some("bytes".to_string()),
        ResolvedTy::CancellationToken => Some("CancellationToken".to_string()),
        ResolvedTy::Duration => Some("duration".to_string()),
        ResolvedTy::Instant => Some("instant".to_string()),
        ResolvedTy::Unit => Some("unit".to_string()),
        ResolvedTy::Never => Some("never".to_string()),
        ResolvedTy::Tuple(items) => Some(format!(
            "tuple$x{}$g",
            mangle_type_list_segment(items, type_param_mode)?
        )),
        ResolvedTy::Array(elem, n) => {
            let elem_seg = mangle_resolved_ty_segment(elem, type_param_mode)?;
            Some(format!("array$x{elem_seg}$c{n}$g"))
        }
        ResolvedTy::Slice(elem) => {
            let elem_seg = mangle_resolved_ty_segment(elem, type_param_mode)?;
            Some(format!("slice$x{elem_seg}$g"))
        }
        ResolvedTy::Named { head, args, .. } => {
            mangle_named_segment(head.registry_key(), args, type_param_mode)
        }
        ResolvedTy::Function {
            capabilities,
            params,
            ret,
        } => mangle_function_like_segment("fn", *capabilities, params, ret, None, type_param_mode),
        ResolvedTy::Closure {
            capabilities,
            params,
            ret,
            captures,
        } => mangle_function_like_segment(
            "closure",
            *capabilities,
            params,
            ret,
            Some(captures),
            type_param_mode,
        ),
        ResolvedTy::Pointer {
            is_mutable,
            pointee,
        } => {
            let seg = mangle_resolved_ty_segment(pointee, type_param_mode)?;
            Some(if *is_mutable {
                format!("ptrmut$x{seg}$g")
            } else {
                format!("ptr$x{seg}$g")
            })
        }
        ResolvedTy::Borrow { pointee } => {
            let seg = mangle_resolved_ty_segment(pointee, type_param_mode)?;
            Some(format!("borrow$x{seg}$g"))
        }
        ResolvedTy::TraitObject { traits } => mangle_trait_object_segment(traits, type_param_mode),
        ResolvedTy::Task(inner) => {
            let seg = mangle_resolved_ty_segment(inner, type_param_mode)?;
            Some(format!("task$x{seg}$g"))
        }
        ResolvedTy::TypeParam { name } => match type_param_mode {
            TypeParamMangle::Concrete => Some(format!("typeparam$x{name}$g")),
            TypeParamMangle::BareKeyFallback => None,
        },
    }
}

/// Render a `$c`-separated list of segments.
fn mangle_type_list_segment(
    types: &[ResolvedTy],
    type_param_mode: TypeParamMangle,
) -> Option<String> {
    let mut out = String::new();
    for (i, ty) in types.iter().enumerate() {
        if i > 0 {
            out.push_str("$c");
        }
        out.push_str(&mangle_resolved_ty_segment(ty, type_param_mode)?);
    }
    Some(out)
}

/// Render a `Named` segment.
fn mangle_named_segment(
    name: &str,
    args: &[ResolvedTy],
    type_param_mode: TypeParamMangle,
) -> Option<String> {
    let mut out = name.replace("::", "$m").replace('.', "$m");
    if !args.is_empty() {
        out.push_str("$l");
        out.push_str(&mangle_type_list_segment(args, type_param_mode)?);
        out.push_str("$g");
    }
    Some(out)
}

/// Render a `Function`/`Closure` segment.
fn mangle_function_like_segment(
    head: &str,
    capabilities: CallableCapabilities,
    params: &[crate::CallableParameter<ResolvedTy>],
    ret: &ResolvedTy,
    captures: Option<&[ResolvedTy]>,
    type_param_mode: TypeParamMangle,
) -> Option<String> {
    let call = match capabilities.call {
        crate::CallableCallMode::Read => "read",
        crate::CallableCallMode::Var => "var",
        crate::CallableCallMode::Once => "once",
    };
    let clone = if capabilities.clone {
        "clone"
    } else {
        "unique"
    };
    let mut params_seg = String::new();
    for (index, parameter) in params.iter().enumerate() {
        if index > 0 {
            params_seg.push_str("$c");
        }
        if parameter.ownership == crate::ParameterOwnership::Consume {
            params_seg.push_str("$kconsume");
        }
        params_seg.push_str(&mangle_resolved_ty_segment(&parameter.ty, type_param_mode)?);
    }
    let ret_seg = mangle_resolved_ty_segment(ret, type_param_mode)?;
    let mut out = format!("{head}$k{call}$k{clone}$x{params_seg}$r{ret_seg}");
    if capabilities.send {
        out.push_str("$ksend");
    }
    if capabilities.wait == crate::CallableWait::Parameter {
        out.push_str("$kparameter");
    }
    if capabilities.wait == crate::CallableWait::Nowait {
        out.push_str("$knowait");
    }
    if capabilities.wait == crate::CallableWait::Suspends {
        out.push_str("$ksuspends");
    }
    if let Some(captures) = captures {
        out.push_str("$e");
        out.push_str(&mangle_type_list_segment(captures, type_param_mode)?);
    }
    out.push_str("$g");
    Some(out)
}

/// Render a `TraitObject` segment.
fn mangle_trait_object_segment(
    traits: &[ResolvedTraitBound],
    type_param_mode: TypeParamMangle,
) -> Option<String> {
    let mut out = String::from("dyn$x");
    for (i, bound) in traits.iter().enumerate() {
        if i > 0 {
            out.push_str("$c");
        }
        out.push_str(&mangle_named_segment(
            &bound.trait_name,
            &bound.args,
            type_param_mode,
        )?);
        let mut assoc_bindings = bound.assoc_bindings.iter().collect::<Vec<_>>();
        assoc_bindings.sort_unstable_by(|(left, _), (right, _)| left.cmp(right));
        for (name, ty) in assoc_bindings {
            out.push_str("$a");
            out.push_str(name);
            out.push_str("$l");
            out.push_str(&mangle_resolved_ty_segment(ty, type_param_mode)?);
            out.push_str("$g");
        }
    }
    out.push_str("$g");
    Some(out)
}

/// Produce the mangled self-type name for a concrete specialized impl.
///
/// For `impl Describe for Wrapper<i64>`: returns `Some("Wrapper$$i64")`.
/// For `impl Describe for Wrapper<string>`: returns `Some("Wrapper$$string")`.
/// Returns `None` when any type arg contains an abstract type parameter, in
/// which case callers fall back to the bare `name`.
///
/// The produced name matches `hew-hir::monomorph::mangle(name, type_args)` for
/// `SymbolClass::Function` — both omit a class prefix and join args with a
/// `$$` then `$` separator, with each arg itself rendered via
/// [`mangle_resolved_ty_segment`] in
/// [`TypeParamMangle::BareKeyFallback`] mode.
#[must_use]
pub fn mangle_impl_self_name(name: &str, type_args: &[ResolvedTy]) -> Option<String> {
    if type_args.is_empty() {
        return None;
    }
    let mut out = String::from(name);
    out.push_str("$$");
    for (i, ty) in type_args.iter().enumerate() {
        if i > 0 {
            out.push('$');
        }
        out.push_str(&mangle_resolved_ty_segment(
            ty,
            TypeParamMangle::BareKeyFallback,
        )?);
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn hashset_impl_receiver_keys_on_builtin_type_head() {
        let receiver =
            ResolvedTy::named_builtin(crate::BuiltinType::HashSet, vec![ResolvedTy::I64]);
        let instance = receiver
            .impl_receiver_instance()
            .expect("HashSet impl identity");
        assert_eq!(
            instance.head,
            TypeHead::Builtin(crate::BuiltinType::HashSet).into()
        );
        assert_eq!(instance.args, vec![ResolvedTy::I64]);
    }

    #[test]
    fn callable_keys_preserve_capabilities_and_capture_storage() {
        use crate::CallableCallMode::{Once, Read, Var};
        let mut keys = rustc_hash::FxHashSet::default();
        let mut canonical = rustc_hash::FxHashSet::default();
        let mut functions = Vec::new();
        for ownership in [
            crate::ParameterOwnership::Borrow,
            crate::ParameterOwnership::Consume,
        ] {
            for call in [Read, Var, Once] {
                for (clone, suspends) in
                    [(false, false), (true, false), (false, true), (true, true)]
                {
                    let capabilities = CallableCapabilities {
                        call,
                        clone,
                        send: false,
                        wait: if suspends {
                            crate::CallableWait::Suspends
                        } else {
                            crate::CallableWait::Omitted
                        },
                    };
                    let function = ResolvedTy::Function {
                        capabilities,
                        params: vec![crate::CallableParameter {
                            ty: ResolvedTy::I64,
                            ownership,
                        }],
                        ret: Box::new(ResolvedTy::Bool),
                    };
                    assert!(functions
                        .iter()
                        .all(|previous| !function.is_storage_congruent_with(previous)));
                    functions.push(function.clone());
                    for ty in [
                        function,
                        ResolvedTy::Closure {
                            capabilities,
                            params: vec![crate::CallableParameter {
                                ty: ResolvedTy::I64,
                                ownership,
                            }],
                            ret: Box::new(ResolvedTy::Bool),
                            captures: vec![ResolvedTy::String],
                        },
                        ResolvedTy::Closure {
                            capabilities,
                            params: vec![crate::CallableParameter {
                                ty: ResolvedTy::I64,
                                ownership,
                            }],
                            ret: Box::new(ResolvedTy::Bool),
                            captures: vec![ResolvedTy::I64],
                        },
                    ] {
                        assert!(keys.insert(
                            mangle_resolved_ty_segment(&ty, TypeParamMangle::Concrete).unwrap()
                        ));
                        assert!(canonical.insert(ty.canonical_string()));
                    }
                }
            }
        }
        let abstract_capture = ResolvedTy::Closure {
            capabilities: CallableCapabilities::default(),
            params: vec![],
            ret: Box::new(ResolvedTy::Unit),
            captures: vec![ResolvedTy::TypeParam {
                name: crate::ParamHead::for_test("T"),
            }],
        };
        assert_eq!(
            mangle_resolved_ty_segment(&abstract_capture, TypeParamMangle::BareKeyFallback),
            None
        );
    }

    #[test]
    fn storage_congruence_uses_nested_builtin_identity() {
        let short = ResolvedTy::named_builtin(
            crate::BuiltinType::Vec,
            vec![ResolvedTy::named_builtin(
                crate::BuiltinType::Sink,
                vec![ResolvedTy::I64],
            )],
        );
        let qualified = ResolvedTy::named_builtin(
            crate::BuiltinType::Vec,
            vec![ResolvedTy::named_builtin(
                crate::BuiltinType::Sink,
                vec![ResolvedTy::I64],
            )],
        );
        assert!(short.is_storage_congruent_with(&qualified));

        let foreign = ResolvedTy::named_for_test("user.stream.Sink", vec![ResolvedTy::I64]);
        assert!(!short.is_storage_congruent_with(&ResolvedTy::named_builtin(
            crate::BuiltinType::Vec,
            vec![foreign]
        )));
        assert!(!ResolvedTy::named_for_test("left.Token", Vec::new())
            .is_storage_congruent_with(&ResolvedTy::named_for_test("right.Token", Vec::new())));
    }

    #[test]
    fn concrete_type_param_mangling_preserves_probe_encoding() {
        let type_param = ResolvedTy::TypeParam {
            name: crate::ParamHead::for_test("T"),
        };
        assert_eq!(
            mangle_resolved_ty_segment(&type_param, TypeParamMangle::Concrete),
            Some("typeparam$xT$g".into())
        );

        let nested = ResolvedTy::named_for_test("Wrapper", vec![type_param]);
        assert_eq!(
            mangle_resolved_ty_segment(&nested, TypeParamMangle::Concrete),
            Some("Wrapper$ltypeparam$xT$g$g".into())
        );
    }

    #[test]
    fn bare_key_type_param_mangling_preserves_fallback() {
        let type_param = ResolvedTy::TypeParam {
            name: crate::ParamHead::for_test("T"),
        };
        assert_eq!(
            mangle_resolved_ty_segment(&type_param, TypeParamMangle::BareKeyFallback),
            None
        );

        let nested = ResolvedTy::named_for_test("Wrapper", vec![type_param]);
        assert_eq!(
            mangle_resolved_ty_segment(&nested, TypeParamMangle::BareKeyFallback),
            None
        );
        assert_eq!(mangle_impl_self_name("Wrapper", &[nested]), None);
    }

    #[test]
    fn builtin_identity_uses_the_carried_discriminant() {
        let builtin_vec = ResolvedTy::Named {
            args: vec![ResolvedTy::I64],
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            is_opaque: false,
        };
        assert!(builtin_vec.is_builtin(BuiltinType::Vec));
        assert!(!builtin_vec.is_builtin(BuiltinType::HashMap));

        let user_vec = ResolvedTy::user_for_test("Vec", vec![]);
        assert!(!user_vec.is_builtin(BuiltinType::Vec));
    }

    #[test]
    fn integer_literal_match_scrutinee_admits_all_integer_widths_only() {
        for ty in [
            ResolvedTy::I8,
            ResolvedTy::I16,
            ResolvedTy::I32,
            ResolvedTy::I64,
            ResolvedTy::U8,
            ResolvedTy::U16,
            ResolvedTy::U32,
            ResolvedTy::U64,
            ResolvedTy::Isize,
            ResolvedTy::Usize,
        ] {
            assert!(
                ty.is_integer_literal_match_scrutinee(),
                "{ty:?} must admit integer literal match predicates"
            );
        }

        for ty in [
            ResolvedTy::F32,
            ResolvedTy::F64,
            ResolvedTy::Bool,
            ResolvedTy::Char,
            ResolvedTy::String,
            ResolvedTy::Unit,
        ] {
            assert!(
                !ty.is_integer_literal_match_scrutinee(),
                "{ty:?} must not admit integer literal match predicates"
            );
        }
    }

    #[test]
    fn from_ty_rejects_ty_var() {
        let var = TypeVar::fresh();
        let result = ResolvedTy::from_ty(&Ty::Var(var));
        assert_eq!(result, Err(BoundaryError::UnresolvedInference { var }));
    }

    #[test]
    fn from_ty_rejects_ty_error() {
        assert_eq!(
            ResolvedTy::from_ty(&Ty::Error),
            Err(BoundaryError::TaintedError)
        );
    }

    #[test]
    fn from_ty_rejects_int_literal() {
        assert_eq!(
            ResolvedTy::from_ty(&Ty::int_literal()),
            Err(BoundaryError::UnmaterializedLiteral { is_integer: true })
        );
    }

    #[test]
    fn from_ty_rejects_float_literal() {
        assert_eq!(
            ResolvedTy::from_ty(&Ty::float_literal()),
            Err(BoundaryError::UnmaterializedLiteral { is_integer: false })
        );
    }

    #[test]
    fn from_ty_rejects_nested_inference_variable_in_named_args() {
        let var = TypeVar::fresh();
        let ty = Ty::named_for_test("Vec", vec![Ty::Var(var)]);
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Err(BoundaryError::UnresolvedInference { var })
        );
    }

    #[test]
    fn from_ty_rejects_nested_error_in_function_return() {
        let ty = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Error),
        };
        assert_eq!(ResolvedTy::from_ty(&ty), Err(BoundaryError::TaintedError));
    }

    #[test]
    fn from_ty_rejects_nested_literal_in_tuple() {
        let ty = Ty::Tuple(vec![Ty::I32, Ty::float_literal()]);
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Err(BoundaryError::UnmaterializedLiteral { is_integer: false })
        );
    }

    #[test]
    fn from_ty_accepts_materialized_int_literal_as_i64() {
        // Contract check: after `materialize_literal_defaults`, the int
        // literal kind becomes I64 (Hew's current default integer width).
        let defaulted = Ty::int_literal().materialize_literal_defaults();
        assert_eq!(ResolvedTy::from_ty(&defaulted), Ok(ResolvedTy::I64));
    }

    #[test]
    fn from_ty_accepts_materialized_float_literal_as_f64() {
        let defaulted = Ty::float_literal().materialize_literal_defaults();
        assert_eq!(ResolvedTy::from_ty(&defaulted), Ok(ResolvedTy::F64));
    }

    #[test]
    fn from_ty_accepts_fully_concrete_named() {
        let ty = Ty::named_for_test("Foo", vec![Ty::I32, Ty::String]);
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Ok(ResolvedTy::named_for_test(
                "Foo",
                vec![ResolvedTy::I32, ResolvedTy::String]
            ))
        );
    }

    #[test]
    fn from_ty_accepts_nested_composites() {
        let ty = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter {
                    ty: Ty::Array(Box::new(Ty::I32), 4),
                    ownership: crate::ParameterOwnership::Consume,
                },
                crate::CallableParameter::borrowed(Ty::Slice(Box::new(Ty::Bool))),
            ],
            ret: Box::new(Ty::Tuple(vec![Ty::String, Ty::Unit])),
        };
        let expected = ResolvedTy::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter {
                    ty: ResolvedTy::Array(Box::new(ResolvedTy::I32), 4),
                    ownership: crate::ParameterOwnership::Consume,
                },
                crate::CallableParameter::borrowed(ResolvedTy::Slice(Box::new(ResolvedTy::Bool))),
            ],
            ret: Box::new(ResolvedTy::Tuple(vec![
                ResolvedTy::String,
                ResolvedTy::Unit,
            ])),
        };
        assert_eq!(ResolvedTy::from_ty(&ty), Ok(expected.clone()));
        assert_eq!(expected.to_ty(), ty);
        assert_eq!(
            expected.canonical_string(),
            "fn(consume [i32;4],[bool])->(string,unit)"
        );
    }

    #[test]
    fn from_ty_accepts_pointer_and_closure() {
        let ty = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::Pointer {
                is_mutable: true,
                pointee: Box::new(Ty::I32),
            })],
            ret: Box::new(Ty::Unit),
            captures: vec![Ty::Bool],
        };
        let expected = ResolvedTy::Closure {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(ResolvedTy::Pointer {
                is_mutable: true,
                pointee: Box::new(ResolvedTy::I32),
            })],
            ret: Box::new(ResolvedTy::Unit),
            captures: vec![ResolvedTy::Bool],
        };
        assert_eq!(ResolvedTy::from_ty(&ty), Ok(expected));
    }

    #[test]
    fn from_ty_accepts_trait_object() {
        let ty = Ty::TraitObject {
            traits: vec![TraitObjectBound {
                trait_name: "Iterator".into(),
                trait_id: None,
                args: vec![Ty::I32],
                assoc_bindings: vec![],
            }],
        };
        let expected = ResolvedTy::TraitObject {
            traits: vec![ResolvedTraitBound {
                trait_name: "Iterator".into(),
                trait_id: None,
                args: vec![ResolvedTy::I32],
                assoc_bindings: vec![],
            }],
        };
        assert_eq!(ResolvedTy::from_ty(&ty), Ok(expected));
    }

    #[test]
    fn from_ty_reports_innermost_trait_object_error() {
        let var = TypeVar::fresh();
        let ty = Ty::TraitObject {
            traits: vec![TraitObjectBound {
                trait_name: "Iterator".into(),
                trait_id: None,
                args: vec![Ty::Var(var)],
                assoc_bindings: vec![],
            }],
        };
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Err(BoundaryError::UnresolvedInference { var })
        );
    }

    #[test]
    fn named_constructor_helpers_set_builtin_explicitly() {
        let user = ResolvedTy::named_for_test("Connection", vec![]);
        assert!(matches!(
            user,
            ResolvedTy::Named { head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)), .. } if head.registry_key() == "Connection"
        ));

        let builtin = ResolvedTy::named_builtin(crate::BuiltinType::Vec, vec![ResolvedTy::I32]);
        assert!(matches!(
            builtin,
            ResolvedTy::Named { head: head @ crate::TypeHead::Builtin(crate::BuiltinType::Vec), .. } if head.registry_key() == "Vec"
        ));
    }

    #[test]
    fn user_facing_display_matches_ty_user_facing() {
        let ty = Ty::named_for_test("Option", vec![Ty::I64]);
        let resolved = ResolvedTy::from_ty(&ty).expect("concrete Ty resolves");
        assert_eq!(
            resolved.user_facing().to_string(),
            ty.user_facing().to_string()
        );
    }

    #[test]
    fn boundary_error_display_is_actionable() {
        let err = BoundaryError::TaintedError;
        let rendered = err.to_string();
        assert!(
            rendered.contains("error-recovery"),
            "expected tainted-error message, got {rendered}"
        );

        let int_err = BoundaryError::UnmaterializedLiteral { is_integer: true };
        assert!(int_err.to_string().contains("integer literal"));

        let float_err = BoundaryError::UnmaterializedLiteral { is_integer: false };
        assert!(float_err.to_string().contains("float literal"));
    }

    // --- Task<T> variant tests ---

    #[test]
    fn task_variant_converts_from_concrete_ty() {
        let ty = Ty::Task(Box::new(Ty::I64));
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Ok(ResolvedTy::Task(Box::new(ResolvedTy::I64)))
        );
    }

    #[test]
    fn task_variant_rejects_nested_inference_var() {
        let var = TypeVar::fresh();
        let ty = Ty::Task(Box::new(Ty::Var(var)));
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Err(BoundaryError::UnresolvedInference { var })
        );
    }

    #[test]
    fn task_display_uses_angle_bracket_spelling() {
        // The `<task<T>>` spelling (with outer angle brackets) signals that
        // this is a compiler-internal type, not a user-writable annotation.
        let resolved = ResolvedTy::Task(Box::new(ResolvedTy::I64));
        assert_eq!(resolved.to_string(), "<task<i64>>");
    }

    #[test]
    fn task_display_nested_named_type() {
        let resolved = ResolvedTy::Task(Box::new(ResolvedTy::named_for_test("User", Vec::new())));
        assert_eq!(resolved.to_string(), "<task<User>>");
    }

    // --- TypeParam variant tests ---

    #[test]
    fn from_ty_preserves_declared_parameter_identity() {
        let ty = Ty::param(crate::ParamHead::for_test("T"));
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Ok(ResolvedTy::TypeParam {
                name: crate::ParamHead::for_test("T")
            })
        );
    }

    #[test]
    fn from_ty_keeps_same_spelled_nominal_distinct() {
        // A no-argument user type whose name is NOT a declared param stays a
        // `Named` even under the scoped converter.
        let ty = Ty::named_for_test("T", vec![]);
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Ok(ResolvedTy::named_for_test("T", vec![]))
        );
    }

    #[test]
    fn type_param_round_trips_losslessly_both_directions() {
        // Non-vacuous round-trip: the variant survives ResolvedTy -> Ty and
        // back to the identical ResolvedTy under the declared scope.
        let resolved = ResolvedTy::TypeParam {
            name: crate::ParamHead::for_test("T"),
        };

        let lowered = resolved.to_ty();
        assert_eq!(lowered, Ty::param(crate::ParamHead::for_test("T")));

        let restored =
            ResolvedTy::from_ty(&lowered).expect("type-param carrier resolves within scope");
        assert_eq!(restored, resolved);
    }

    #[test]
    fn nested_type_param_round_trips_inside_composites() {
        // Vec<T> as a user-named composite carrying an abstract argument.
        let resolved = ResolvedTy::named_for_test(
            "Vec",
            vec![ResolvedTy::TypeParam {
                name: crate::ParamHead::for_test("T"),
            }],
        );
        let restored = ResolvedTy::from_ty(&resolved.to_ty())
            .expect("nested type-param resolves within scope");
        assert_eq!(restored, resolved);
    }

    #[test]
    fn parameter_conversion_still_rejects_inference_variables() {
        // The scope must not weaken the fail-closed contract for genuine
        // checker-internal leaks.
        let var = TypeVar::fresh();
        let ty = Ty::Tuple(vec![
            Ty::param(crate::ParamHead::for_test("T")),
            Ty::Var(var),
        ]);
        assert_eq!(
            ResolvedTy::from_ty(&ty),
            Err(BoundaryError::UnresolvedInference { var })
        );
    }

    #[test]
    fn type_param_display_is_bare_name() {
        let resolved = ResolvedTy::TypeParam {
            name: crate::ParamHead::for_test("T"),
        };
        assert_eq!(resolved.to_string(), "T");
    }

    fn all_resolved_ty_mangle_samples() -> Vec<ResolvedTy> {
        let param = crate::ParamHead::for_test("T");
        vec![
            ResolvedTy::GenericCallable {
                parameters: vec![crate::CallableTypeParameter {
                    parameter: param,
                    bounds: vec![],
                }],
                callable: Box::new(ResolvedTy::Function {
                    capabilities: CallableCapabilities::default(),
                    params: vec![crate::CallableParameter::borrowed(ResolvedTy::TypeParam {
                        name: param,
                    })],
                    ret: Box::new(ResolvedTy::I64),
                }),
            },
            ResolvedTy::I8,
            ResolvedTy::I16,
            ResolvedTy::I32,
            ResolvedTy::I64,
            ResolvedTy::U8,
            ResolvedTy::U16,
            ResolvedTy::U32,
            ResolvedTy::U64,
            ResolvedTy::Isize,
            ResolvedTy::Usize,
            ResolvedTy::F32,
            ResolvedTy::F64,
            ResolvedTy::Bool,
            ResolvedTy::Char,
            ResolvedTy::String,
            ResolvedTy::Bytes,
            ResolvedTy::CancellationToken,
            ResolvedTy::Duration,
            ResolvedTy::Unit,
            ResolvedTy::Never,
            ResolvedTy::Tuple(vec![ResolvedTy::I64]),
            ResolvedTy::Array(Box::new(ResolvedTy::I64), 4),
            ResolvedTy::Slice(Box::new(ResolvedTy::I64)),
            ResolvedTy::Generator {
                yields: Box::new(ResolvedTy::I64),
                returns: Box::new(ResolvedTy::Unit),
                producers: vec![],
            },
            ResolvedTy::named_for_test("Sample", vec![]),
            ResolvedTy::Function {
                capabilities: CallableCapabilities::default(),
                params: vec![],
                ret: Box::new(ResolvedTy::Unit),
            },
            ResolvedTy::Closure {
                capabilities: CallableCapabilities::default(),
                params: vec![],
                ret: Box::new(ResolvedTy::Unit),
                captures: vec![ResolvedTy::I64],
            },
            ResolvedTy::Pointer {
                is_mutable: false,
                pointee: Box::new(ResolvedTy::I64),
            },
            ResolvedTy::Pointer {
                is_mutable: true,
                pointee: Box::new(ResolvedTy::I64),
            },
            ResolvedTy::Borrow {
                pointee: Box::new(ResolvedTy::I64),
            },
            ResolvedTy::TraitObject {
                traits: vec![ResolvedTraitBound {
                    trait_name: "Display".into(),
                    trait_id: None,
                    args: vec![],
                    assoc_bindings: vec![],
                }],
            },
            ResolvedTy::Task(Box::new(ResolvedTy::I64)),
            ResolvedTy::TypeParam { name: param },
        ]
    }

    #[test]
    fn every_structural_mangled_head_is_reserved_in_structural_encoder_heads() {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        enum MangleCategory {
            Primitive,
            CancellationToken,
            Named,
            Structural,
        }

        // Exhaustive match over `ResolvedTy` so adding any new variant requires
        // classifying its mangled head here.
        let classify = |ty: &ResolvedTy| match ty {
            ResolvedTy::I8
            | ResolvedTy::I16
            | ResolvedTy::I32
            | ResolvedTy::I64
            | ResolvedTy::U8
            | ResolvedTy::U16
            | ResolvedTy::U32
            | ResolvedTy::U64
            | ResolvedTy::Isize
            | ResolvedTy::Usize
            | ResolvedTy::F32
            | ResolvedTy::F64
            | ResolvedTy::Bool
            | ResolvedTy::Char
            | ResolvedTy::String
            | ResolvedTy::Bytes
            | ResolvedTy::Duration
            | ResolvedTy::Instant => MangleCategory::Primitive,
            ResolvedTy::CancellationToken => MangleCategory::CancellationToken,
            ResolvedTy::Named { .. } => MangleCategory::Named,
            ResolvedTy::GenericCallable { .. }
            | ResolvedTy::Unit
            | ResolvedTy::Never
            | ResolvedTy::Tuple(_)
            | ResolvedTy::Array(_, _)
            | ResolvedTy::Slice(_)
            | ResolvedTy::Generator { .. }
            | ResolvedTy::Function { .. }
            | ResolvedTy::Closure { .. }
            | ResolvedTy::Pointer { .. }
            | ResolvedTy::Borrow { .. }
            | ResolvedTy::TraitObject { .. }
            | ResolvedTy::Task(_)
            | ResolvedTy::TypeParam { .. } => MangleCategory::Structural,
        };

        let samples = all_resolved_ty_mangle_samples();

        let mut seen_structural_heads = std::collections::BTreeSet::new();
        for sample in &samples {
            let segment = mangle_resolved_ty_segment(sample, TypeParamMangle::Concrete)
                .unwrap_or_else(|| panic!("expected concrete mangle segment for {sample:?}"));
            let head = segment.split('$').next().expect("non-empty segment head");
            match classify(sample) {
                MangleCategory::Primitive => {
                    assert!(
                        crate::ty::PRIMITIVE_ALIASES
                            .iter()
                            .any(|(canonical, _)| *canonical == head),
                        "primitive segment `{head}` for {sample:?} missing from PRIMITIVE_ALIASES"
                    );
                    assert!(
                        crate::ty::is_reserved_type_name(head),
                        "primitive segment `{head}` must be reserved"
                    );
                }
                MangleCategory::CancellationToken => {
                    assert_eq!(head, BuiltinType::CancellationToken.canonical_name());
                    assert!(crate::ty::is_reserved_type_name(head));
                }
                MangleCategory::Named => {}
                MangleCategory::Structural => {
                    assert!(
                        crate::ty::STRUCTURAL_ENCODER_HEADS.contains(&head),
                        "structural mangled head `{head}` (from `{segment}` for {sample:?}) \
                         is missing from STRUCTURAL_ENCODER_HEADS"
                    );
                    assert!(
                        crate::ty::is_reserved_type_name(head),
                        "structural mangled head `{head}` must be reserved"
                    );
                    seen_structural_heads.insert(head.to_string());
                }
            }
        }

        let expected: std::collections::BTreeSet<String> = crate::ty::STRUCTURAL_ENCODER_HEADS
            .iter()
            .map(|head| (*head).to_string())
            .collect();
        assert_eq!(
            seen_structural_heads, expected,
            "STRUCTURAL_ENCODER_HEADS must match the exact set of structural heads emitted by \
             mangle_resolved_ty_segment"
        );
    }
}
