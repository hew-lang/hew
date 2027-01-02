//! Internal type representation for the Hew type checker.
//!
//! This module defines `Ty`, the core type representation used throughout
//! the type checker. Types are structural and support substitution for
//! type inference variables.

use crate::builtin_names::BuiltinNamedType;
use crate::builtin_type::{lookup_builtin_type, BuiltinType};
use rustc_hash::FxHashMap as HashMap;
use std::cell::Cell;
use std::fmt;
use std::marker::PhantomData;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::Arc;

/// A unique type variable ID for inference.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeVar(pub u32);

/// Counter for generating fresh type variables outside a [`TypeVarScope`].
static NEXT_TYPE_VAR: AtomicU32 = AtomicU32::new(0);

thread_local! {
    /// The next variable of the scope this thread is in.
    static SCOPED_TYPE_VAR: Cell<Option<u32>> = const { Cell::new(None) };
}

/// Numbers one compile's type variables from zero, whatever this process
/// compiled before it or compiles beside it. No type that still holds a
/// variable may enter or leave the scope.
#[derive(Debug)]
pub struct TypeVarScope {
    previous: Option<u32>,
    thread: PhantomData<*const ()>,
}

impl TypeVarScope {
    #[must_use]
    pub fn enter() -> Self {
        Self {
            previous: SCOPED_TYPE_VAR.replace(Some(0)),
            thread: PhantomData,
        }
    }
}

impl Drop for TypeVarScope {
    fn drop(&mut self) {
        SCOPED_TYPE_VAR.set(self.previous);
    }
}

fn builtin_named_type_from_builtin(builtin: Option<BuiltinType>) -> Option<BuiltinNamedType> {
    match builtin {
        Some(BuiltinType::Stream) => Some(BuiltinNamedType::Stream),
        Some(BuiltinType::Sink) => Some(BuiltinNamedType::Sink),

        Some(
            BuiltinType::CancellationToken
            | BuiltinType::Option
            | BuiltinType::Result
            | BuiltinType::Vec
            | BuiltinType::HashMap
            | BuiltinType::HashSet
            | BuiltinType::VecIter
            | BuiltinType::HashMapIter
            | BuiltinType::Task
            | BuiltinType::ActorCall
            | BuiltinType::Children
            | BuiltinType::StartKeys
            | BuiltinType::Generator
            | BuiltinType::Range
            | BuiltinType::Rc
            | BuiltinType::Weak
            | BuiltinType::NodeId
            | BuiltinType::Location
            | BuiltinType::HewActor
            | BuiltinType::BoxedActor
            | BuiltinType::ActorState
            | BuiltinType::MachineState
            | BuiltinType::ActorHandle
            | BuiltinType::ActorFn
            | BuiltinType::CrashInfo
            | BuiltinType::CrashAction
            | BuiltinType::CrashNotification
            | BuiltinType::CrashKind
            | BuiltinType::MonitorId
            | BuiltinType::DownTarget
            | BuiltinType::DownReason
            | BuiltinType::DownNotification
            | BuiltinType::SendError
            | BuiltinType::NodeError
            | BuiltinType::LookupError
            | BuiltinType::PublishError
            | BuiltinType::LinkError
            | BuiltinType::MonitorRef
            | BuiltinType::Iterator
            | BuiltinType::Unit
            | BuiltinType::Duration
            | BuiltinType::Instant
            | BuiltinType::Timestamp
            | BuiltinType::Trap
            | BuiltinType::DataValue
            | BuiltinType::I8
            | BuiltinType::I16
            | BuiltinType::I32
            | BuiltinType::I64
            | BuiltinType::U8
            | BuiltinType::U16
            | BuiltinType::U32
            | BuiltinType::U64
            | BuiltinType::Isize
            | BuiltinType::Usize
            | BuiltinType::F32
            | BuiltinType::F64
            | BuiltinType::Bool
            | BuiltinType::Char
            | BuiltinType::String
            | BuiltinType::Bytes,
        )
        | None => None,
    }
}

impl TypeVar {
    /// Create a type variable that is unique in this thread's
    /// [`TypeVarScope`], or in the process outside one.
    #[must_use]
    pub fn fresh() -> Self {
        if let Some(next) = SCOPED_TYPE_VAR.get() {
            SCOPED_TYPE_VAR.set(Some(next + 1));
            return Self(next);
        }
        Self(NEXT_TYPE_VAR.fetch_add(1, Ordering::Relaxed))
    }

    /// Reset the type variable counter.
    ///
    /// Only available in test builds. Production code must never reset the
    /// counter; doing so outside a single-threaded test context causes two
    /// distinct inference variables to share the same ID (a silent
    /// non-determinism source when nextest runs tests in parallel).
    #[cfg(test)]
    pub fn reset() {
        NEXT_TYPE_VAR.store(0, Ordering::Relaxed);
    }
}

impl fmt::Display for TypeVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "?T{}", self.0)
    }
}

/// A single trait bound in a trait object.
///
#[derive(Debug, Clone)]
pub struct TraitObjectBound {
    /// Trait name
    pub trait_name: String,
    /// The trait the bound names: a declared trait, or the sourceless row of a
    /// compiler predicate (`Send`, `Clone`). A declared trait is never a
    /// predicate, whatever its spelling (R2). `None` only for a bound whose
    /// trait did not resolve (already reported). This is the bound's identity.
    pub trait_id: Option<crate::DefId>,
    /// Type arguments
    pub args: Vec<Ty>,
    /// Associated-type bindings projected on this trait object bound.
    ///
    /// Stored sorted by associated-type name at type-resolution boundaries so
    /// equality, hashing, display, and vtable-key construction are canonical.
    pub assoc_bindings: Vec<(String, Ty)>,
}

impl TraitObjectBound {
    /// A source trait named `Clone` adds methods, never a copy operation.
    pub(crate) fn shares_box(ids: impl Iterator<Item = Option<crate::DefId>>) -> bool {
        ids.flatten()
            .any(|id| id == crate::DefTable::predicate(crate::Predicate::Clone))
    }

    fn render(&self, f: &mut fmt::Formatter<'_>, spelling: Spelling) -> fmt::Result {
        write!(f, "{}", self.trait_name)?;
        if !self.args.is_empty() || !self.assoc_bindings.is_empty() {
            write!(f, "<")?;
            let mut needs_comma = false;
            for arg in &self.args {
                if needs_comma {
                    write!(f, ", ")?;
                }
                arg.render(f, spelling)?;
                needs_comma = true;
            }
            for (name, ty) in &self.assoc_bindings {
                if needs_comma {
                    write!(f, ", ")?;
                }
                write!(f, "{name} = ")?;
                ty.render(f, spelling)?;
                needs_comma = true;
            }
            write!(f, ">")?;
        }
        Ok(())
    }

    /// Order a trait object's bounds canonically, so every spelling of one
    /// set of traits is one type (R1): declared traits by identity first, then
    /// compiler predicates, then unresolved bounds (already reported).
    pub fn sort_canonical(bounds: &mut [Self]) {
        bounds.sort_by_key(|bound| {
            let rank = match bound.trait_id {
                Some(id) if crate::DefTable::as_predicate(id).is_some() => 1,
                Some(_) => 0,
                None => 2,
            };
            (rank, bound.trait_id)
        });
    }
}

// The trait's identity is `trait_id`; `trait_name` is display data and never
// takes part in equality, hashing or ordering.
impl PartialEq for TraitObjectBound {
    fn eq(&self, other: &Self) -> bool {
        self.trait_id == other.trait_id
            && self.args == other.args
            && self.assoc_bindings == other.assoc_bindings
    }
}

impl Eq for TraitObjectBound {}

impl std::hash::Hash for TraitObjectBound {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.trait_id.hash(state);
        self.args.hash(state);
        self.assoc_bindings.hash(state);
    }
}

/// The identity a named type's head resolves to.
///
/// Equality, hashing and ordering of a head are decided by its identity; the
/// spelling a nominal or parameter head carries is display data only, so two
/// same-leaf declarations from different modules never compare equal.
#[derive(Debug, Clone, Copy)]
pub enum TypeHead {
    /// A declared nominal: record, enum, machine, supervisor, opaque or extern
    /// type, identity alias.
    Nominal(NominalHead),
    /// The handle type of a declared actor.
    Actor(NominalHead),
    /// A compiler-owned type: `Vec`, `Option`, `HashMap`, `Rc`, `Stream`, ...
    Builtin(BuiltinType),
    /// A generic binder.
    Param(ParamHead),
}

/// A nominal identity with the spelling it renders as.
#[derive(Debug, Clone, Copy)]
pub struct NominalHead {
    pub id: crate::NominalId,
    /// Display only; never compared.
    pub spelling: hew_parser::ast::Symbol,
}

/// A generic binder's declaration-owned identity and display spelling.
#[derive(Debug, Clone, Copy)]
pub struct ParamHead {
    pub id: crate::TypeParamId,
    pub spelling: hew_parser::ast::Symbol,
}

impl ParamHead {
    /// The trait receiver binder occupies a reserved position outside explicit parameters.
    #[must_use]
    pub fn receiver(owner: crate::DefId) -> Self {
        Self::new(
            crate::TypeParamId::new(owner, usize::from(u16::MAX)),
            hew_parser::ast::Symbol::intern("Self"),
        )
    }

    #[must_use]
    pub fn is_receiver(self) -> bool {
        self.id.is_receiver()
    }

    #[must_use]
    pub fn new(id: crate::TypeParamId, spelling: hew_parser::ast::Symbol) -> Self {
        Self { id, spelling }
    }

    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn for_test(spelling: &str) -> Self {
        Self::new(
            crate::TypeParamId::new(crate::DefId::for_test(format!("#parameter {spelling}")), 0),
            hew_parser::ast::Symbol::intern(spelling),
        )
    }
}
impl PartialEq for ParamHead {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}
impl Eq for ParamHead {}
impl std::hash::Hash for ParamHead {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.id.hash(state);
    }
}
impl PartialOrd for ParamHead {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl Ord for ParamHead {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.id.cmp(&other.id)
    }
}
impl fmt::Display for ParamHead {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.spelling.fmt(f)
    }
}

impl NominalHead {
    #[must_use]
    pub fn new(id: crate::NominalId, spelling: &str) -> Self {
        Self {
            id,
            spelling: hew_parser::ast::Symbol::intern(spelling),
        }
    }
}

/// The discriminant and identity a head is compared by.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum HeadIdentity {
    Nominal(crate::NominalId),
    Actor(crate::NominalId),
    Builtin(BuiltinType),
    Param(crate::TypeParamId),
}

impl TypeHead {
    fn identity(self) -> HeadIdentity {
        match self {
            Self::Nominal(head) => HeadIdentity::Nominal(head.id),
            Self::Actor(head) => HeadIdentity::Actor(head.id),
            Self::Builtin(builtin) => HeadIdentity::Builtin(builtin),
            Self::Param(head) => HeadIdentity::Param(head.id),
        }
    }

    /// The head a declared nominal names: a std declaration that is a
    /// compiler builtin is that builtin, every other declaration its own
    /// nominal rendered by its path.
    #[must_use]
    pub fn of_declaration(defs: &crate::DefTable, nominal: crate::NominalId) -> Self {
        if let Some(known) = crate::KnownDecl::of(nominal) {
            return known.head();
        }
        let declaration = nominal.declaration();
        if let Some(builtin) = defs.declared_builtin(declaration) {
            return Self::Builtin(builtin);
        }
        Self::Nominal(NominalHead::new(nominal, defs.path(declaration)))
    }

    /// The declaration this head names: a nominal's or actor's own, a
    /// builtin's std declaration when it has one.
    #[must_use]
    pub fn declaration(self, defs: &crate::DefTable) -> Option<crate::NominalId> {
        match self {
            Self::Nominal(head) | Self::Actor(head) => Some(head.id),
            Self::Builtin(builtin) => defs.builtin_declaration(builtin),
            Self::Param(_) => None,
        }
    }

    /// A resolved generic binder.
    #[must_use]
    pub fn param(parameter: ParamHead) -> Self {
        Self::Param(parameter)
    }

    /// The declaration path or builtin spelling used when keying or emitting
    /// an impl receiver of this head.
    #[must_use]
    pub fn receiver_path<'a>(&self, defs: &'a crate::DefTable) -> &'a str {
        self.declaration(defs).map_or_else(
            || self.spelling(),
            |nominal| defs.path(nominal.declaration()),
        )
    }

    /// The name a string-keyed registry filed this head's declaration under.
    ///
    /// TRANSITION: WHY some registries still index by rendered
    /// name. WHEN registries are keyed by head identity. WHAT delete
    /// `registry_key`.
    #[must_use]
    pub fn registry_key(self) -> &'static str {
        match self {
            Self::Builtin(builtin) => builtin
                .source_owned_path()
                .or_else(|| crate::builtin_enums::monomorphic_canonical_name(builtin))
                .unwrap_or_else(|| builtin.canonical_name()),
            _ => self.spelling(),
        }
    }

    #[must_use]
    pub fn is_param(self) -> bool {
        matches!(self, Self::Param(_))
    }

    #[must_use]
    pub fn is_actor(self) -> bool {
        matches!(self, Self::Actor(_))
    }

    /// Whether this head names a source-declared nominal or a binder, the
    /// set a `builtin: None` carrier used to mean.
    #[must_use]
    pub fn is_user(self) -> bool {
        matches!(self, Self::Nominal(_) | Self::Param(_))
    }

    /// The spelling this head renders as in diagnostics and dumps.
    #[must_use]
    pub fn spelling(self) -> &'static str {
        match self {
            Self::Nominal(head) | Self::Actor(head) => head.spelling.as_str(),
            Self::Builtin(builtin) => builtin.canonical_name(),
            Self::Param(head) => head.spelling.as_str(),
        }
    }

    /// The builtin this head is, when it is one.
    #[must_use]
    pub fn builtin(self) -> Option<BuiltinType> {
        match self {
            Self::Builtin(builtin) => Some(builtin),
            _ => None,
        }
    }

    /// The declared nominal this head names, for a nominal or actor head.
    #[must_use]
    pub fn nominal(self) -> Option<crate::NominalId> {
        match self {
            Self::Nominal(head) | Self::Actor(head) => Some(head.id),
            _ => None,
        }
    }
}

impl PartialEq for TypeHead {
    fn eq(&self, other: &Self) -> bool {
        self.identity() == other.identity()
    }
}

impl Eq for TypeHead {}

impl std::hash::Hash for TypeHead {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.identity().hash(state);
    }
}

/// Ordered strictly by [`HeadIdentity`] (kind rank, then declaration, builtin,
/// or parameter identity index) so `Ord` agrees with `Eq` and `Hash` even when
/// the same declaration carries different display spellings.
impl PartialOrd for TypeHead {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TypeHead {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        fn rank(identity: HeadIdentity) -> (u8, u32, u32) {
            match identity {
                HeadIdentity::Nominal(id) => (0, id.declaration().index_u32(), 0),
                HeadIdentity::Actor(id) => (1, id.declaration().index_u32(), 0),
                HeadIdentity::Builtin(builtin) => (2, builtin as u32, 0),
                HeadIdentity::Param(id) => match id.owner {
                    crate::ParamOwner::Declaration(def) => {
                        (3, def.index_u32(), u32::from(id.index))
                    }
                    crate::ParamOwner::Builtin(builtin) => (4, builtin as u32, u32::from(id.index)),
                },
            }
        }
        rank(self.identity()).cmp(&rank(other.identity()))
    }
}

/// A resolved trait reference: the trait's declaration identity and its type
/// arguments. Every bound, supertrait and `dyn` component names a trait this
/// way, so a user trait spelled like a compiler predicate stays distinct.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TraitRef {
    pub trait_id: crate::DefId,
    pub args: Vec<Ty>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum HashSetLoweringTypeKey {
    I64,
    U64,
    String,
}

/// A callable body, independent of its linker spelling.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum EffectBody {
    Declaration(crate::DefId),
    /// Deferred execution of a named generator, separate from its creator.
    Generator(crate::DefId),
    /// Deferred execution of a generator block.
    GeneratorBlock(crate::check::SpanKey),
    /// Also identifies the lifted body of a fork block.
    Closure(crate::check::SpanKey),
}

/// One possible producer of an inferred generator, with its complete generic
/// environment. This evidence survives value-preserving annotations and joins;
/// its instantiated frame determines whether the generator is transferable.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct GeneratorProducer<T> {
    pub body: EffectBody,
    pub arguments: Vec<(ParamHead, T)>,
}

impl<T> GeneratorProducer<T> {
    pub fn map<U>(&self, mut f: impl FnMut(&T) -> U) -> GeneratorProducer<U> {
        GeneratorProducer {
            body: self.body.clone(),
            arguments: self
                .arguments
                .iter()
                .map(|(parameter, ty)| (*parameter, f(ty)))
                .collect(),
        }
    }
}

/// The internal representation of a type in Hew.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Ty {
    // Primitives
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
    /// Distinct from `i64` (which is always fixed 64-bit).
    Isize,
    /// Platform-sized unsigned integer: 32-bit on WASM32, 64-bit on native.
    /// Distinct from `u64` (which is always fixed 64-bit).
    Usize,
    /// 32-bit floating point
    F32,
    /// 64-bit floating point
    F64,
    /// An integer literal's type while no use has fixed its width. Every type
    /// that mentions `var` shares its required width, defaulting to `i64`.
    IntLiteral {
        /// The inference identity the literal's uses share.
        var: TypeVar,
        /// A float context can select the type unless an integer-only operator
        /// (such as bitwise complement) requires an integer.
        widens: bool,
    },
    /// A float literal's type while no use has fixed its width; `f64` if none
    /// does.
    FloatLiteral(TypeVar),
    /// Boolean
    Bool,
    /// Unicode character
    Char,
    /// UTF-8 string
    String,
    /// Ref-counted byte buffer
    Bytes,
    /// Ref-counted cancellation token handle
    CancellationToken,
    /// Duration in nanoseconds (distinct from i64)
    Duration,
    /// Unit type (void)
    Unit,
    /// Never type (diverging, `!`)
    Never,

    // Inference
    /// Unresolved type variable
    Var(TypeVar),

    // Composites
    /// Tuple type: `(T1, T2, ...)`
    Tuple(Vec<Ty>),
    /// Fixed-size array: `[T; N]`
    Array(Box<Ty>, u64),
    /// Slice: `[T]`
    Slice(Box<Ty>),

    /// Named types: declared nominals, actor handles, compiler builtins and
    /// generic binders, told apart by their head's identity.
    Named {
        head: TypeHead,
        /// Generic type arguments
        args: Vec<Ty>,
    },

    /// A generator whose possible producers remain known. `Send` requires a
    /// checked retained-frame obligation for every instantiated producer.
    Generator {
        yields: Box<Ty>,
        returns: Box<Ty>,
        producers: Vec<GeneratorProducer<Ty>>,
    },

    /// Function type: `fn(T1, T2) -> R`
    Function {
        /// Invocation and duplication guarantees of this callable value.
        capabilities: crate::CallableCapabilities,
        /// Parameter types
        params: Vec<crate::CallableParameter<Ty>>,
        /// Return type
        ret: Box<Ty>,
    },

    /// A callable whose own binders are instantiated independently at each use.
    GenericCallable {
        parameters: Vec<crate::CallableTypeParameter<TraitObjectBound>>,
        callable: Box<Ty>,
    },

    /// The concrete type of one closure literal or of a named function used
    /// as a value. Its body decides whether a call suspends and its captures
    /// decide whether the value crosses a task boundary; a written `fn` type
    /// erases both.
    Closure {
        /// Invocation and duplication guarantees of this concrete closure.
        capabilities: crate::CallableCapabilities,
        /// Parameter types
        params: Vec<crate::CallableParameter<Ty>>,
        /// Return type
        ret: Box<Ty>,
        /// Types of captured variables from the enclosing scope
        captures: Vec<Ty>,
        /// The body whose checked effect every call through this type inherits.
        identity: EffectBody,
    },

    /// Pointer types (FFI)
    Pointer {
        /// Whether the pointer is mutable
        is_mutable: bool,
        /// Pointee type
        pointee: Box<Ty>,
    },

    /// Immutable foreign boundary view `&T`. Distinct from
    /// `Pointer { is_mutable: false }`: this carrier is non-owning, never
    /// retained on copy, and classified `View` for drop purposes. Written
    /// borrow types are admitted only in extern function signatures.
    Borrow {
        /// Foreign-view pointee type.
        pointee: Box<Ty>,
    },

    /// Trait object: `dyn Trait` or `dyn (Trait1 + Trait2)`
    TraitObject {
        /// Trait bounds
        traits: Vec<TraitObjectBound>,
    },

    /// Inferred scoped task handle produced by `fork`.
    /// Source annotations cannot name this type.
    Task(Box<Ty>),

    /// Deferred associated-type projection: `T::Bar` where `T` is a generic
    /// type parameter with a trait bound that declares `type Bar`.
    ///
    /// Produced by the resolver when it sees `T::Bar` in a type expression and
    /// `T` is a known type parameter whose bounds include a trait declaring
    /// `Bar`. The variant carries the declaring trait application and the
    /// associated type name. Substitution collapses this
    /// to the impl's binding once `base` becomes concrete (see
    /// `Checker::project_assoc_types`).
    ///
    /// Display: `<base>::<assoc>` (e.g. `I::Item`).
    ///
    /// Strings are boxed to keep the variant under the `result_large_err`
    /// clippy threshold (Ty appears as both arms of `UnifyError::Mismatch`).
    AssocType {
        /// Carrier of the type parameter (`Ty::Named { name: "I", args: [] }`
        /// at registration time; may become a concrete `Ty` after
        /// monomorphization substitutes the type-arg).
        base: Box<Ty>,
        /// Trait declaration that declares the associated type.
        trait_id: crate::DefId,
        /// Display name of the declaring trait.
        trait_name: Box<str>,
        /// Arguments of the declaring trait application, when supplied by a bound.
        trait_args: Box<[Ty]>,
        /// Associated type name (e.g. `"Item"`).
        assoc_name: Box<str>,
    },

    /// Error recovery — a type that unifies with anything
    Error,
}

/// Constructors for hand-built types in tests.
#[cfg(any(test, feature = "test"))]
impl Ty {
    /// A declared nominal minted in this thread's fixture table, rendered as
    /// `path`. Two fixture types with one path are one identity.
    #[doc(hidden)]
    #[must_use]
    pub fn named_for_test(path: &str, args: Vec<Ty>) -> Ty {
        if args.is_empty() {
            if let Some(primitive) = Ty::from_name(path) {
                return primitive;
            }
        }
        if let Some(builtin) = lookup_builtin_type(path) {
            return Ty::named_head(TypeHead::Builtin(builtin), args);
        }
        if let Some(known) = crate::KnownDecl::ALL
            .into_iter()
            .find(|known| known.path() == path)
        {
            return Ty::named_head(known.head(), args);
        }
        Ty::Named {
            head: TypeHead::Nominal(NominalHead::new(crate::NominalId::for_test(path), path)),
            args,
        }
    }

    /// The declared nominal a checker's table established at `path`.
    ///
    /// # Panics
    ///
    /// Panics when the table has no declaration at `path`.
    #[doc(hidden)]
    #[must_use]
    pub fn named_in(defs: &crate::DefTable, path: &str, args: Vec<Ty>) -> Ty {
        let declaration = defs
            .lookup_path(path)
            .unwrap_or_else(|| panic!("no declaration `{path}` in the table"));
        Ty::named_head(
            TypeHead::Nominal(NominalHead::new(
                crate::NominalId::of_declaration(declaration),
                defs.path(declaration),
            )),
            args,
        )
    }

    /// The handle type of the actor a checker's table established at `path`.
    #[doc(hidden)]
    #[must_use]
    pub fn actor_in(defs: &crate::DefTable, path: &str, args: Vec<Ty>) -> Ty {
        match Ty::named_in(defs, path, args) {
            Ty::Named {
                head: TypeHead::Nominal(actor),
                args,
            } => Ty::actor_handle(actor, args),
            other => other,
        }
    }

    /// A user declaration at `path` in this thread's fixture table, even
    /// when its spelling matches a builtin's.
    #[doc(hidden)]
    #[must_use]
    pub fn user_for_test(path: &str, args: Vec<Ty>) -> Ty {
        Ty::Named {
            head: TypeHead::Nominal(NominalHead::new(crate::NominalId::for_test(path), path)),
            args,
        }
    }

    /// The handle type of a fixture actor.
    #[doc(hidden)]
    #[must_use]
    pub fn actor_for_test(path: &str, args: Vec<Ty>) -> Ty {
        Ty::actor_handle(
            NominalHead::new(crate::NominalId::for_test(path), path),
            args,
        )
    }
}

/// A substitution mapping type variables to concrete types.
///
/// Snapshots share immutable mappings. The first inference write after a
/// snapshot copies only the index of the recent ones, so speculative probes and checker
/// branches remain independent and cost the same in a program of any size.
#[derive(Debug, Clone, Default)]
pub struct Substitution {
    settled: Arc<HashMap<TypeVar, Ty>>,
    /// Takes precedence over `settled`.
    recent: Arc<HashMap<TypeVar, Arc<Ty>>>,
}

impl Substitution {
    /// The recent mappings a snapshot may have to copy, unless a snapshot
    /// from before them is still alive.
    const RECENT: usize = 64;

    /// Create an empty substitution.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Insert a mapping after resolving and occurs-checking it.
    ///
    /// # Errors
    /// Returns an occurs-check error when the resolved mapping would introduce
    /// an infinite type or substitution cycle.
    #[allow(
        clippy::result_large_err,
        reason = "UnifyError intentionally carries concrete Ty values for diagnostics"
    )]
    pub fn insert(&mut self, var: TypeVar, ty: &Ty) -> Result<(), crate::unify::UnifyError> {
        let resolved = ty.apply_subst(self);
        if resolved.contains_var(var) {
            return Err(crate::unify::UnifyError::OccursCheck { var, ty: resolved });
        }
        if self.recent.len() >= Self::RECENT {
            if let Some(settled) = Arc::get_mut(&mut self.settled) {
                let recent = Arc::unwrap_or_clone(std::mem::take(&mut self.recent));
                settled.extend(
                    recent
                        .into_iter()
                        .map(|(var, ty)| (var, Arc::unwrap_or_clone(ty))),
                );
            }
        }
        Arc::make_mut(&mut self.recent).insert(var, Arc::new(resolved));
        Ok(())
    }

    /// Look up a type variable in the substitution.
    #[must_use]
    pub fn lookup(&self, var: TypeVar) -> Option<&Ty> {
        self.recent
            .get(&var)
            .map(AsRef::as_ref)
            .or_else(|| self.settled.get(&var))
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.recent.is_empty() && self.settled.is_empty()
    }

    /// Get all mappings.
    #[cfg(test)]
    pub(crate) fn mappings(&self) -> HashMap<TypeVar, Ty> {
        let mut mappings = (*self.settled).clone();
        mappings.extend(self.recent.iter().map(|(var, ty)| (*var, (**ty).clone())));
        mappings
    }

    /// Snapshot the current substitution state for rollback.
    #[must_use]
    pub fn snapshot(&self) -> Self {
        self.clone()
    }

    /// Restore the substitution to a previous snapshot.
    pub fn restore(&mut self, snapshot: Self) {
        *self = snapshot;
    }

    /// Walk a variable to its final resolved type.
    #[must_use]
    pub fn resolve(&self, ty: &Ty) -> Ty {
        ty.apply_subst(self)
    }

    /// Follow variable links from `ty` to the unbound variable or the first
    /// non-variable type that ends its chain. `insert` occurs-checks every
    /// mapping, so a chain always ends.
    fn chain_end<'a>(&'a self, mut ty: &'a Ty) -> &'a Ty {
        while let Some(next) = ty.inference_var().and_then(|var| self.lookup(var)) {
            ty = next;
        }
        ty
    }
}

/// Canonical primitive-type alias table: each row is
/// `(canonical_name, all_aliases_including_canonical)`.
///
/// The **canonical name** (`row.0`) is the first alias and is what
/// `canonical_lowering_name` returns.  All other aliases in `row.1` are
/// user-facing spellings that the parser and type-checker accept.
///
/// This is the **single source of truth** for primitive name resolution
/// (`primitive_from_name`, `canonical_lowering_name`, and the completion
/// engine's primitive-name list in `hew-analysis` all derive from here).
/// The wire-boundary contract lives separately in
/// `compiler/hew-types/src/type_descriptor.rs`'s `canonical_string()` (the
/// `hew-wirecodec` crate this table's `PRIMITIVE_DESCS` twin once fed has
/// been retired).
///
/// Row order: numeric types first (signed, then unsigned, then floats),
/// followed by non-numeric scalars, then the special forms `()` and `!`.
pub const PRIMITIVE_ALIASES: &[(&str, &[&str])] = &[
    ("i8", &["i8"]),
    ("i16", &["i16"]),
    ("i32", &["i32"]),
    ("i64", &["i64"]),
    ("u8", &["u8"]),
    ("u16", &["u16"]),
    ("u32", &["u32"]),
    ("u64", &["u64"]),
    ("isize", &["isize"]),
    ("usize", &["usize"]),
    ("f32", &["f32"]),
    ("f64", &["f64"]),
    ("bool", &["bool"]),
    ("char", &["char"]),
    ("string", &["string"]),
    ("bytes", &["bytes"]),
    ("duration", &["duration"]),
    // Unit's type-system spelling is `()`, while wirecodec also accepts `unit`.
    ("()", &["()"]),
    // Not in wirecodec: Never has no wire representation.
    ("!", &["!"]),
];

/// Structural type-encoder heads emitted for non-primitive `ResolvedTy`
/// shapes (`tuple$x...$g`, `array$x...$g`, `fn$x...$r...$g`, etc.).
///
/// Reserved vocabulary emitted by
/// `compiler/hew-types/src/resolved_ty.rs::mangle_resolved_ty_segment`.
pub const STRUCTURAL_ENCODER_HEADS: &[&str] = &[
    "tuple",
    "array",
    "slice",
    "fn",
    "closure",
    "ptr",
    "ptrmut",
    "borrow",
    "dyn",
    "task",
    "gen",
    "unit",
    "never",
    "typeparam",
];

/// Return `true` if `name` is reserved for a compiler-emitted type fragment.
///
/// These spellings appear unescaped in the type manglers, so declarations
/// using them would collide with the compiler's own type vocabulary. The
/// primitive table is the canonical source for primitive names;
/// `CancellationToken` is a separately encoded compiler leaf.
///
/// `()` and `!` are excluded because neither is a valid declaration identifier.
#[must_use]
pub fn is_reserved_type_name(name: &str) -> bool {
    if name == BuiltinType::CancellationToken.canonical_name()
        || STRUCTURAL_ENCODER_HEADS.contains(&name)
    {
        return true;
    }
    for (_canonical, aliases) in PRIMITIVE_ALIASES {
        if aliases.contains(&name) && name != "()" && name != "!" {
            return true;
        }
    }
    false
}

/// Return the alias slice for the given canonical primitive name.
///
/// Intended for use in `const` initializers in downstream crates that need
/// to reference an alias list without duplicating the string literals. No
/// current caller (the `hew-wirecodec` crate this was built for has been
/// retired), kept as the public accessor for `PRIMITIVE_ALIASES`.
///
/// # Panics
///
/// Panics (at compile time when used in a `const` context) if `canonical`
/// does not appear as a row key in `PRIMITIVE_ALIASES`.
#[must_use]
pub const fn aliases_for(canonical: &str) -> &'static [&'static str] {
    let needle = canonical.as_bytes();
    let mut i = 0;
    while i < PRIMITIVE_ALIASES.len() {
        let key = PRIMITIVE_ALIASES[i].0.as_bytes();
        if bytes_eq(needle, key) {
            return PRIMITIVE_ALIASES[i].1;
        }
        i += 1;
    }
    panic!("aliases_for: unknown canonical primitive name");
}

/// Byte-by-byte equality check usable in `const fn` context.
const fn bytes_eq(a: &[u8], b: &[u8]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let mut i = 0;
    while i < a.len() {
        if a[i] != b[i] {
            return false;
        }
        i += 1;
    }
    true
}

impl Ty {
    /// Suggested bound for a second owner of a plain trait object.
    pub(crate) fn shared_object_alternative(&self) -> Option<String> {
        let Self::TraitObject { traits } = self else {
            return None;
        };
        // The spelling matters only for the suggested edit. Appending
        // `Clone` next to a user trait of that name would repeat a bound.
        if self.is_shared_trait_object()
            || traits
                .iter()
                .any(|bound| bound.trait_name == crate::Predicate::Clone.spelling())
        {
            return None;
        }
        let mut traits = traits.clone();
        traits.push(TraitObjectBound {
            trait_name: crate::Predicate::Clone.spelling().to_string(),
            trait_id: Some(crate::DefTable::predicate(crate::Predicate::Clone)),
            args: Vec::new(),
            assoc_bindings: Vec::new(),
        });
        Some(Self::TraitObject { traits }.user_facing().to_string())
    }

    /// Whether a trait object shares a counted box on copy.
    #[must_use]
    pub fn is_shared_trait_object(&self) -> bool {
        matches!(self, Self::TraitObject { traits } if TraitObjectBound::shares_box(traits.iter().map(|bound| bound.trait_id)))
    }

    fn primitive_from_name(name: &str) -> Option<Ty> {
        for (canonical, aliases) in PRIMITIVE_ALIASES {
            if aliases.contains(&name) {
                return Self::from_canonical_primitive_name(canonical);
            }
        }
        None
    }

    /// Resolve a canonical primitive name (the first alias in
    /// `PRIMITIVE_ALIASES`) to the corresponding `Ty` variant.
    fn from_canonical_primitive_name(canonical: &str) -> Option<Ty> {
        Some(match canonical {
            "i8" => Ty::I8,
            "i16" => Ty::I16,
            "i32" => Ty::I32,
            "i64" => Ty::I64,
            "u8" => Ty::U8,
            "u16" => Ty::U16,
            "u32" => Ty::U32,
            "u64" => Ty::U64,
            "isize" => Ty::Isize,
            "usize" => Ty::Usize,
            "f32" => Ty::F32,
            "f64" => Ty::F64,
            "bool" => Ty::Bool,
            "char" => Ty::Char,
            "string" => Ty::String,
            "bytes" => Ty::Bytes,
            "duration" => Ty::Duration,
            "()" => Ty::Unit,
            "!" => Ty::Never,
            _ => return None,
        })
    }

    /// Canonical mapping from type-name strings (including user-facing aliases)
    /// to primitive `Ty` variants.  Returns `None` for non-primitive names.
    ///
    /// This is the **single source of truth** — every call site that needs to
    /// resolve a type name string to a `Ty` must go through this function.
    #[must_use]
    pub fn from_name(name: &str) -> Option<Ty> {
        Self::primitive_from_name(name)
    }

    /// Canonical internal lowering spelling used when serializing resolved
    /// types back into `TypeExpr`s for downstream codegen consumers.
    ///
    /// `Ty::Unit` is intentionally excluded because it lowers structurally to
    /// `TypeExpr::Tuple([])` rather than through a primitive named spelling.
    #[must_use]
    pub fn canonical_lowering_name(&self) -> Option<&'static str> {
        Some(match self {
            Ty::I8 => "i8",
            Ty::I16 => "i16",
            Ty::I32 => "i32",
            Ty::I64 => "i64",
            Ty::U8 => "u8",
            Ty::U16 => "u16",
            Ty::U32 => "u32",
            Ty::U64 => "u64",
            Ty::Isize => "isize",
            Ty::Usize => "usize",
            Ty::F32 => "f32",
            Ty::F64 => "f64",
            Ty::Bool => "bool",
            Ty::Char => "char",
            Ty::String => "string",
            Ty::Bytes => "bytes",
            Ty::Duration => "duration",
            Ty::Never => "!",
            _ => return None,
        })
    }

    /// Wrap this type for user-facing display without changing internal identity.
    #[must_use]
    pub fn user_facing(&self) -> UserFacingTy<'_> {
        UserFacingTy(self)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "type display covers all type variants recursively"
    )]
    fn render(&self, f: &mut fmt::Formatter<'_>, spelling: Spelling) -> fmt::Result {
        match self {
            Ty::I8 => write!(f, "i8"),
            Ty::I16 => write!(f, "i16"),
            Ty::I32 => write!(f, "i32"),
            Ty::I64 => write!(f, "i64"),
            Ty::U8 => write!(f, "u8"),
            Ty::U16 => write!(f, "u16"),
            Ty::U32 => write!(f, "u32"),
            Ty::U64 => write!(f, "u64"),
            Ty::Isize => write!(f, "isize"),
            Ty::Usize => write!(f, "usize"),
            Ty::F32 => write!(f, "f32"),
            Ty::F64 => write!(f, "f64"),
            Ty::IntLiteral { .. } => write!(f, "<int literal>"),
            Ty::FloatLiteral(_) => write!(f, "<float literal>"),
            Ty::Bool => write!(f, "bool"),
            Ty::Char => write!(f, "char"),
            Ty::String => write!(f, "string"),
            Ty::Bytes => write!(f, "bytes"),
            Ty::CancellationToken => write!(f, "CancellationToken"),
            Ty::Duration => write!(f, "duration"),
            Ty::Unit => write!(f, "()"),
            Ty::Never => write!(f, "!"),
            Ty::Var(v) => match spelling {
                Spelling::Internal => write!(f, "{v}"),
                Spelling::Source => write!(f, "_"),
            },
            Ty::Generator {
                yields, returns, ..
            } => {
                write!(f, "Generator<")?;
                yields.render(f, spelling)?;
                write!(f, ", ")?;
                returns.render(f, spelling)?;
                write!(f, ">")
            }
            Ty::Tuple(elems) => {
                write!(f, "(")?;
                for (i, elem) in elems.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    elem.render(f, spelling)?;
                }
                write!(f, ")")
            }
            Ty::Array(elem, size) => {
                write!(f, "[")?;
                elem.render(f, spelling)?;
                write!(f, "; {size}]")
            }
            Ty::Slice(elem) => {
                write!(f, "[")?;
                elem.render(f, spelling)?;
                write!(f, "]")
            }
            // An anonymous actor's handle has no nominal: it reads like the
            // `fn` type it mirrors.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::ActorFn),
                args,
                ..
            } if args.len() == 2 => {
                write!(f, "actor(")?;
                match &args[0] {
                    Ty::Unit => {}
                    Ty::Tuple(items) => {
                        for (i, item) in items.iter().enumerate() {
                            if i > 0 {
                                write!(f, ", ")?;
                            }
                            item.render(f, spelling)?;
                        }
                    }
                    single => single.render(f, spelling)?,
                }
                write!(f, ")")?;
                if !matches!(args[1], Ty::Unit) {
                    write!(f, " -> ")?;
                    args[1].render(f, spelling)?;
                }
                Ok(())
            }
            Ty::Named { head, args } => {
                f.write_str(head.spelling())?;
                if !args.is_empty() {
                    write!(f, "<")?;
                    for (i, arg) in args.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        // A completion request names a private handler protocol.
                        // Show the inference hole a caller can actually write.
                        if spelling == Spelling::Source
                            && *head == crate::KnownDecl::ActorError.head()
                            && i == 1
                            && crate::actor_delivery::is_completion_request(arg)
                        {
                            f.write_str("_")?;
                        } else {
                            arg.render(f, spelling)?;
                        }
                    }
                    write!(f, ">")?;
                }
                Ok(())
            }
            Ty::Function {
                capabilities,
                params,
                ret,
            }
            | Ty::Closure {
                capabilities,
                params,
                ret,
                ..
            } => {
                write!(f, "fn{capabilities}(")?;
                for (i, param) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    if param.ownership == crate::ParameterOwnership::Consume {
                        write!(f, "consume ")?;
                    }
                    param.ty.render(f, spelling)?;
                }
                write!(f, ") -> ")?;
                ret.render(f, spelling)
            }
            Ty::GenericCallable {
                parameters,
                callable,
            } => {
                let (capabilities, params, ret) = callable
                    .callable_signature()
                    .expect("quantified callable wraps a callable signature");
                write!(f, "fn{capabilities}<")?;
                for (index, parameter) in parameters.iter().enumerate() {
                    if index != 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}", parameter.parameter)?;
                    for (index, bound) in parameter.bounds.iter().enumerate() {
                        write!(f, "{}", if index == 0 { ": " } else { " + " })?;
                        bound.render(f, spelling)?;
                    }
                }
                write!(f, ">(")?;
                for (index, param) in params.iter().enumerate() {
                    if index != 0 {
                        write!(f, ", ")?;
                    }
                    if param.ownership == crate::ParameterOwnership::Consume {
                        write!(f, "consume ")?;
                    }
                    param.ty.render(f, spelling)?;
                }
                write!(f, ") -> ")?;
                ret.render(f, spelling)
            }
            Ty::Pointer {
                is_mutable,
                pointee,
            } => {
                if *is_mutable {
                    write!(f, "*mut ")?;
                } else {
                    write!(f, "*const ")?;
                }
                pointee.render(f, spelling)
            }
            Ty::Borrow { pointee } => {
                write!(f, "&")?;
                pointee.render(f, spelling)
            }
            Ty::TraitObject { traits } => {
                write!(f, "dyn ")?;
                if traits.len() != 1 {
                    write!(f, "(")?;
                }
                for (index, bound) in traits.iter().enumerate() {
                    if index != 0 {
                        write!(f, " + ")?;
                    }
                    bound.render(f, spelling)?;
                }
                if traits.len() != 1 {
                    write!(f, ")")?;
                }
                Ok(())
            }
            Ty::Task(inner) => {
                write!(f, "<task<")?;
                inner.render(f, spelling)?;
                write!(f, ">>")
            }
            Ty::AssocType {
                base, assoc_name, ..
            } => {
                base.render(f, spelling)?;
                write!(f, ".{assoc_name}")
            }
            Ty::Error => write!(f, "<error>"),
        }
    }

    #[must_use]
    fn canonical_named_builtin(name: &str) -> Option<&'static str> {
        if let Some(fact) = crate::builtin_enums::monomorphic_builtin_enum(name) {
            if name == fact.canonical_name {
                return Some(fact.canonical_name);
            }
        }
        lookup_builtin_type(name).map(BuiltinType::canonical_name)
    }

    /// Whether `name` spells a primitive, a builtin type or a marker trait.
    #[must_use]
    pub fn is_well_known_type_name(name: &str) -> bool {
        Self::from_name(name).is_some()
            || Self::canonical_named_builtin(name).is_some()
            || crate::traits::MarkerTrait::from_name(name).is_some()
    }

    #[must_use]
    pub fn type_name(&self) -> Option<&str> {
        match self {
            Ty::Named { head, .. } => Some(head.registry_key()),
            _ => None,
        }
    }

    /// Whether two type-name spellings are candidates for the same nominal type
    /// under the permissive suffix rule used inside `unify`.
    ///
    /// Two distinct module-qualified names never match — module identity is
    /// authoritative (`a.Reply` ≠ `b.Reply`). A bare name matches a qualified
    /// name with the same final segment when at most one side is qualified.
    ///
    /// This rule is deliberately permissive: it accepts a bare name that
    /// arrived from another module's frame (a callee's bare return type, a
    /// prelude stdlib type, a builtin handle) against its qualified spelling.
    /// It CANNOT, on its own, tell a same-def alias from a cross-owner
    /// collision — a root-local `Widget` and an imported `widgeti8.Widget` share
    /// a final segment yet are DISTINCT nominal types. That
    /// discrimination requires the checker's resolution tables and is enforced
    /// by `nominal_owner_conflict` at every checker unification boundary BEFORE
    /// this permissive rule is reached; see `canonical_nominal_name`.
    #[must_use]
    pub fn names_match_qualified(a: &str, b: &str) -> bool {
        if a == b {
            return true;
        }
        let a_qualified = a.contains('.');
        let b_qualified = b.contains('.');
        // Distinct module-qualified names are distinct nominal types.
        if a_qualified && b_qualified {
            return false;
        }
        let a_bare = a.rsplit_once('.').map_or(a, |(_, leaf)| leaf);
        let b_bare = b.rsplit_once('.').map_or(b, |(_, leaf)| leaf);
        a_bare == b_bare
    }

    #[must_use]
    pub fn contains_interceptor_token(&self) -> bool {
        matches!(self, Ty::Named { head, .. } if *head == crate::KnownDecl::Call.head() || *head == crate::KnownDecl::Outcome.head())
            || self.any_child(&Ty::contains_interceptor_token)
    }

    #[must_use]
    pub fn contains_task(&self) -> bool {
        matches!(self, Ty::Task(_)) || self.any_child(&Ty::contains_task)
    }

    #[must_use]
    pub fn contains_instant(&self) -> bool {
        matches!(
            self,
            Ty::Named {
                head: TypeHead::Builtin(BuiltinType::Instant),
                ..
            }
        ) || self.any_child(&Ty::contains_instant)
    }

    #[must_use]
    pub fn contains_error(&self) -> bool {
        matches!(self, Ty::Error) || self.any_child(&Ty::contains_error)
    }

    /// Whether this type contains a dynamic trait object at any depth.
    #[must_use]
    pub fn contains_trait_object(&self) -> bool {
        matches!(self, Ty::TraitObject { .. }) || self.any_child(&Ty::contains_trait_object)
    }

    /// The type arguments an impl receiver of this type binds: a named type's
    /// arguments, a tuple's elements or an array's element type.
    #[must_use]
    pub fn impl_receiver_args(&self) -> &[Ty] {
        match self {
            Self::Named { args, .. } => args,
            Self::Tuple(elements) => elements,
            Self::Array(element, _) => std::slice::from_ref(element),
            _ => &[],
        }
    }

    /// Whether an impl receiver of this type has no declaration of its own.
    #[must_use]
    pub fn is_structural_impl_receiver(&self) -> bool {
        matches!(self, Self::Tuple(_) | Self::Array(..))
    }

    #[must_use]
    pub fn has_inference_var(&self) -> bool {
        match self {
            Ty::Var(_) => true,
            Ty::Tuple(elems) => elems.iter().any(Ty::has_inference_var),
            Ty::Array(elem, _) | Ty::Slice(elem) => elem.has_inference_var(),
            Ty::Named { args, .. } => args.iter().any(Ty::has_inference_var),
            Ty::Function { params, ret, .. } => {
                params
                    .iter()
                    .any(|parameter| parameter.ty.has_inference_var())
                    || ret.has_inference_var()
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                params
                    .iter()
                    .any(|parameter| parameter.ty.has_inference_var())
                    || ret.has_inference_var()
                    || captures.iter().any(Ty::has_inference_var)
            }
            Ty::Pointer { pointee, .. } => pointee.has_inference_var(),
            Ty::TraitObject { traits } => traits.iter().any(|bound| {
                bound.args.iter().any(Ty::has_inference_var)
                    || bound
                        .assoc_bindings
                        .iter()
                        .any(|(_, ty)| ty.has_inference_var())
            }),
            Ty::Task(inner) => inner.has_inference_var(),
            Ty::AssocType {
                base, trait_args, ..
            } => base.has_inference_var() || trait_args.iter().any(Ty::has_inference_var),
            _ => false,
        }
    }

    /// True when this type still carries an unresolved associated-type
    /// projection (`C::Item`) anywhere inside it.
    ///
    /// Projection collapse replaces a projection with the impl's declared
    /// binding, so a surviving `AssocType` means the carrier was not resolvable
    /// — the type is not yet decidable and any capability answer about it would
    /// be a guess.
    #[must_use]
    pub fn contains_assoc_type(&self) -> bool {
        matches!(self, Ty::AssocType { .. }) || self.any_child(&Ty::contains_assoc_type)
    }

    // -- Constructor helpers: all produce Ty::Named --

    /// Construct `Option<inner>`.
    #[must_use]
    pub fn option(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Option, vec![inner])
    }

    /// Construct `Result<ok, err>`.
    #[must_use]
    pub fn result(ok: Ty, err: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Result, vec![ok, err])
    }

    /// Construct the handle type of actor `name` with its own type arguments.
    ///
    /// An actor is the type of its handle: `spawn Orders { ... }` has type
    /// `Orders`, and `Orders` written in a field, parameter, return or element
    /// position is this type. The actor's declaration name and type arguments
    /// ride the `Named` carrier, so every consumer that reads a nominal's name
    /// reads the actor's own identity.
    #[must_use]
    pub fn actor_handle(actor: NominalHead, args: Vec<Ty>) -> Ty {
        Ty::Named {
            head: TypeHead::Actor(actor),
            args,
        }
    }

    /// The handle type of an actor whose identity is already a `Ty::Named`.
    ///
    /// Anything else yields `Ty::Error`, so a caller that lost the actor
    /// identity fails closed instead of minting a handle over a wrong carrier.
    #[must_use]
    pub fn actor_handle_of(actor: &Ty) -> Ty {
        match actor {
            Ty::Named {
                head: TypeHead::Nominal(actor) | TypeHead::Actor(actor),
                args,
            } => Ty::actor_handle(*actor, args.clone()),
            _ => Ty::Error,
        }
    }

    /// The local, retainable set handle `Children<A>`.
    #[must_use]
    pub fn children(member: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Children, vec![member])
    }

    /// A refusal keeps the exact member type so that retry returns this same result.
    #[must_use]
    pub fn start_result(member: Ty) -> Ty {
        let error =
            crate::actor_delivery::nominal(crate::KnownDecl::StartError, vec![member.clone()]);
        Self::result(member, error)
    }

    /// Construct `Stream<inner>`.
    #[must_use]
    pub fn stream(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Stream, vec![inner])
    }

    /// Construct `Sink<inner>`.
    #[must_use]
    pub fn sink(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Sink, vec![inner])
    }

    /// Construct `actor(M) -> R` — the anonymous-actor handle type.
    ///
    /// `M` is the message type (single param, a `Tuple` for multi-param, or
    /// `Unit` for a zero-arg actor); `R` is the reply type (`Unit` for a
    /// tell-shaped actor, or the declared `-> R` reply for an ask-shaped one).
    /// Send iff both `M` and `R` are Send (the message and reply cross the
    /// actor boundary). A PID-like handle, distinct from the pipe
    /// substrate: it has no `.recv()` / `.send_half()` / `.recv_half()` surface.
    #[must_use]
    pub fn actor_fn(msg: Ty, reply: Ty) -> Ty {
        Self::builtin_named(BuiltinType::ActorFn, vec![msg, reply])
    }

    /// Extract `(M, R)` from `actor(M) -> R`, or `None` if this is not one.
    #[must_use]
    pub fn as_actor_fn(&self) -> Option<(&Ty, &Ty)> {
        match self {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::ActorFn),
                args,
                ..
            } if args.len() == 2 => Some((&args[0], &args[1])),
            _ => None,
        }
    }

    /// Construct `SendError` — error type for tell-shaped lambda-actor calls.
    ///
    /// # Panics
    ///
    /// Panics if the generated stdlib enum catalog is inconsistent.
    #[must_use]
    pub fn send_error() -> Ty {
        crate::builtin_enums::monomorphic_builtin_enum_ty("SendError")
            .expect("generated builtin enum catalog must contain SendError")
    }

    /// Construct `ActorError<E>` without an addressed request. The handler
    /// signature determines `E`, and a rejecting policy adds the request type.
    #[must_use]
    pub fn actor_error(error: Ty) -> Ty {
        Self::actor_error_with_request(error, Self::never_type())
    }

    /// Construct the completion envelope with its inferred sealed request.
    #[must_use]
    pub fn actor_error_with_request(error: Ty, request: Ty) -> Ty {
        crate::actor_delivery::nominal(crate::KnownDecl::ActorError, vec![error, request])
    }

    /// Construct `Never` — the uninhabited stdlib enum that stands in for an
    /// `ActorError` parameter a call site can never produce.
    #[must_use]
    pub fn never_type() -> Ty {
        crate::actor_delivery::nominal(crate::KnownDecl::Never, Vec::new())
    }

    /// Construct `LinkError` — error type for `link(handle)` calls.
    ///
    /// The concrete enum (`AlreadyLinked`, `TargetDead`) is declared in
    /// `std/builtins.hew`. At the checker
    /// layer this is a named-type marker, consistent with `SendError`.
    ///
    /// # Panics
    ///
    /// Panics if the generated stdlib enum catalog is inconsistent.
    #[must_use]
    pub fn link_error() -> Ty {
        crate::builtin_enums::monomorphic_builtin_enum_ty("LinkError")
            .expect("generated builtin enum catalog must contain LinkError")
    }

    /// Construct `MonitorRef` — handle returned by `monitor(handle)`.
    ///
    /// The struct is declared in `std/link_monitor.hew` and registered via
    /// `register_builtin_monitor_ref_surface`. Keep the source declaration
    /// identity here: a bare `MonitorRef` could be a user type and cannot
    /// select the runtime lifecycle.
    #[must_use]
    pub fn monitor_ref() -> Ty {
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::MonitorRef),
            args: vec![],
        }
    }

    /// Return the fixed bit-width of this integer type, or `None` for
    /// platform-sized types (`isize`/`usize`) whose width is target-dependent.
    ///
    /// Used by the width-conversion method family to determine admissibility of
    /// infallible `.to_<W>()`: only fixed-width, same-sign, strictly-wider pairs
    /// are permitted without a fallible wrapper.
    #[must_use]
    pub fn integer_bit_width(&self) -> Option<u8> {
        match self {
            Ty::I8 | Ty::U8 => Some(8),
            Ty::I16 | Ty::U16 => Some(16),
            Ty::I32 | Ty::U32 => Some(32),
            Ty::I64 | Ty::U64 => Some(64),
            // isize/usize and non-integer types have no fixed width.
            _ => None,
        }
    }

    /// Construct `Generator<yields, returns>`.
    #[must_use]
    pub fn generator(yields: Ty, returns: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Generator, vec![yields, returns])
    }

    /// Construct `Range<inner>`.
    #[must_use]
    pub fn range(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Range, vec![inner])
    }

    /// Construct `Rc<inner>`.
    #[must_use]
    pub fn rc(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Rc, vec![inner])
    }

    /// Construct `Weak<inner>`.
    #[must_use]
    pub fn weak(inner: Ty) -> Ty {
        Self::builtin_named(BuiltinType::Weak, vec![inner])
    }

    // -- Accessor helpers: match on Named patterns --

    /// If this is `Option<T>`, return `Some(&T)`.
    #[must_use]
    pub fn as_option(&self) -> Option<&Ty> {
        match self {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Option),
                args,
                ..
            } if args.len() == 1 => Some(&args[0]),
            _ => None,
        }
    }

    /// If this is `Result<T, E>`, return `Some((&T, &E))`.
    #[must_use]
    pub fn as_result(&self) -> Option<(&Ty, &Ty)> {
        match self {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Result),
                args,
                ..
            } if args.len() == 2 => Some((&args[0], &args[1])),
            _ => None,
        }
    }

    /// If this is a declared actor's handle type, return it.
    ///
    /// The handle IS the actor type, so the returned `Ty` carries the actor's
    /// own name and type arguments; a consumer that needs the identity reads
    /// them off the `Named` carrier.
    #[must_use]
    pub fn as_actor_handle(&self) -> Option<&Ty> {
        match self {
            Ty::Named {
                head: crate::TypeHead::Actor(_),
                ..
            } => Some(self),
            _ => None,
        }
    }

    /// The bare nominal carrier of an actor handle: the same name and type
    /// arguments with no handle discriminator.
    #[must_use]
    pub fn actor_handle_nominal(&self) -> Option<Ty> {
        let (actor, args) = self.actor_handle_identity()?;
        Some(Ty::Named {
            head: TypeHead::Nominal(actor),
            args: args.to_vec(),
        })
    }

    /// The actor declaration and type arguments of an actor handle.
    #[must_use]
    pub fn actor_handle_identity(&self) -> Option<(NominalHead, &[Ty])> {
        match self {
            Ty::Named {
                head: TypeHead::Actor(actor),
                args,
            } => Some((*actor, args.as_slice())),
            _ => None,
        }
    }

    /// If this names an actor reference, return its nominal carrier.
    #[must_use]
    pub fn as_local_actor_ref(&self) -> Option<&Ty> {
        self.as_actor_handle()
    }

    /// Whether this type addresses a local actor for a lifecycle boundary.
    ///
    /// An anonymous actor's handle carries its message and reply rather than an
    /// actor nominal it has none of, so it is not an `as_local_actor_ref`, but
    /// it addresses an actor the same way and closes the same way.
    #[must_use]
    pub fn addresses_local_actor(&self) -> bool {
        self.as_local_actor_ref().is_some()
            || matches!(
                self,
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::ActorFn),
                    ..
                }
            )
    }

    fn as_single_arg_builtin_named(&self, kind: BuiltinNamedType) -> Option<&Ty> {
        match self {
            Ty::Named { head, args }
                if builtin_named_type_from_builtin(head.builtin()) == Some(kind)
                    && args.len() == 1 =>
            {
                Some(&args[0])
            }
            _ => None,
        }
    }

    /// If this is `Stream<T>`, return `Some(&T)`.
    #[must_use]
    pub fn as_stream(&self) -> Option<&Ty> {
        self.as_single_arg_builtin_named(BuiltinNamedType::Stream)
    }

    /// If this is `Sink<T>`, return `Some(&T)`.
    #[must_use]
    pub fn as_sink(&self) -> Option<&Ty> {
        self.as_single_arg_builtin_named(BuiltinNamedType::Sink)
    }

    /// If this is `Generator<Y, R>`, return `Some((&Y, &R))`.
    #[must_use]
    pub fn as_generator(&self) -> Option<(&Ty, &Ty)> {
        match self {
            Ty::Generator {
                yields, returns, ..
            } => Some((yields, returns)),
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Generator),
                args,
                ..
            } if args.len() == 2 => Some((&args[0], &args[1])),
            _ => None,
        }
    }

    #[must_use]
    pub fn contains_inferred_generator(&self) -> bool {
        matches!(self, Self::Generator { .. }) || self.any_child(&Self::contains_inferred_generator)
    }

    /// Whether this value's type can carry a generator, including an erased view.
    #[must_use]
    pub fn contains_generator(&self) -> bool {
        self.as_generator().is_some() || self.any_child(&Self::contains_generator)
    }

    /// Mutable storage keeps its declared generator view; construction origins
    /// remain in the checker's value-flow facts rather than freezing the first
    /// assignment's producer into the binding type.
    pub(crate) fn erase_generator_producers(&self) -> Self {
        match self {
            Self::Generator {
                yields, returns, ..
            } => Self::generator(
                yields.erase_generator_producers(),
                returns.erase_generator_producers(),
            ),
            _ => self.map_children(&mut Self::erase_generator_producers),
        }
    }

    /// If this is `Range<T>`, return `Some(&T)`.
    #[must_use]
    pub fn as_range(&self) -> Option<&Ty> {
        match self {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Range),
                args,
                ..
            } if args.len() == 1 => Some(&args[0]),
            _ => None,
        }
    }

    #[must_use]
    pub fn builtin_named(kind: BuiltinType, args: Vec<Ty>) -> Ty {
        Ty::Named {
            args,
            head: crate::TypeHead::Builtin(kind),
        }
    }

    /// A named type with `head`; a bare `CancellationToken` is its own
    /// primitive carrier.
    #[must_use]
    pub fn named_head(head: TypeHead, args: Vec<Ty>) -> Ty {
        if head == TypeHead::Builtin(BuiltinType::CancellationToken) && args.is_empty() {
            return Ty::CancellationToken;
        }
        Ty::Named { head, args }
    }

    /// The head of a named type.
    #[must_use]
    pub fn head(&self) -> Option<TypeHead> {
        match self {
            Ty::Named { head, .. } => Some(*head),
            _ => None,
        }
    }

    /// The builtin a named type's head is, when it is one.
    #[must_use]
    pub fn named_builtin(&self) -> Option<BuiltinType> {
        self.head().and_then(TypeHead::builtin)
    }

    /// Check if this is a numeric type (integer or float).
    #[must_use]
    pub fn is_numeric(&self) -> bool {
        self.is_integer() || self.is_float()
    }

    /// Check if this is a numeric literal kind awaiting coercion/defaulting.
    #[must_use]
    pub fn is_numeric_literal(&self) -> bool {
        matches!(self, Ty::IntLiteral { .. } | Ty::FloatLiteral(_))
    }

    /// Check if this is an integer literal kind awaiting coercion/defaulting.
    #[must_use]
    pub fn is_integer_literal(&self) -> bool {
        matches!(self, Ty::IntLiteral { .. })
    }

    /// A fresh open integer literal type.
    #[must_use]
    pub fn int_literal() -> Self {
        Ty::IntLiteral {
            var: TypeVar::fresh(),
            widens: true,
        }
    }

    /// A fresh open float literal type.
    #[must_use]
    pub fn float_literal() -> Self {
        Ty::FloatLiteral(TypeVar::fresh())
    }

    /// Whether an open literal type occurs in this type.
    #[must_use]
    pub fn contains_open_literal(&self) -> bool {
        self.is_numeric_literal() || self.any_child(&Self::contains_open_literal)
    }

    /// The inference identity of an open literal type.
    #[must_use]
    pub fn literal_var(&self) -> Option<TypeVar> {
        match self {
            Ty::IntLiteral { var, .. } | Ty::FloatLiteral(var) => Some(*var),
            _ => None,
        }
    }

    /// Check if this is a float literal kind awaiting coercion/defaulting.
    #[must_use]
    pub fn is_float_literal(&self) -> bool {
        matches!(self, Ty::FloatLiteral(_))
    }

    /// Whether a resolved type has a structural rendering: a value `f"{v:?}"`
    /// can spell from its own parts. A pending inference variable defers - the
    /// surrounding inference reports its own error - and a user declaration
    /// renders through its declared fields; a compiler carrier renders only
    /// when its builtin identity says it has structure.
    #[must_use]
    pub fn renders_structurally(&self) -> bool {
        match self {
            Ty::Var(_)
            | Ty::Error
            | Ty::I8
            | Ty::I16
            | Ty::I32
            | Ty::I64
            | Ty::U8
            | Ty::U16
            | Ty::U32
            | Ty::U64
            | Ty::Isize
            | Ty::Usize
            | Ty::F32
            | Ty::F64
            | Ty::IntLiteral { .. }
            | Ty::FloatLiteral(_)
            | Ty::Bool
            | Ty::Char
            | Ty::String
            | Ty::Unit => true,
            Ty::Tuple(members) => members.iter().all(Ty::renders_structurally),
            Ty::Array(element, _) => element.renders_structurally(),
            Ty::Named { head, args } => {
                !head.is_actor()
                    && head.builtin().is_none_or(BuiltinType::renders_structurally)
                    && args.iter().all(Ty::renders_structurally)
            }
            _ => false,
        }
    }

    /// Materialize any remaining numeric literal kinds to their canonical
    /// concrete defaults for downstream consumers that require fixed widths.
    #[must_use]
    pub fn materialize_literal_defaults(&self) -> Ty {
        match self {
            Ty::IntLiteral { .. } => Ty::I64,
            Ty::FloatLiteral(_) => Ty::F64,
            _ => self.map_children(&mut |child| child.materialize_literal_defaults()),
        }
    }

    /// Check if this is the bytes type.
    #[must_use]
    pub fn is_bytes(&self) -> bool {
        matches!(self, Ty::Bytes)
    }

    /// Check if this is the duration type.
    #[must_use]
    pub fn is_duration(&self) -> bool {
        matches!(self, Ty::Duration)
    }

    /// Check if this is the wall-clock `timestamp` primitive.
    #[must_use]
    pub fn is_timestamp(&self) -> bool {
        matches!(self, Ty::Named { head: crate::TypeHead::Builtin(BuiltinType::Timestamp), args } if args.is_empty())
    }

    /// The `instant` primitive.
    #[must_use]
    pub const fn instant() -> Self {
        Self::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Instant),
            args: Vec::new(),
        }
    }

    /// Check if this is the `instant` type.
    #[must_use]
    pub fn is_instant(&self) -> bool {
        matches!(
            self,
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Instant),
                ..
            }
        )
    }

    /// Check if this is an integer type.
    #[must_use]
    pub fn is_integer(&self) -> bool {
        matches!(
            self,
            Ty::I8
                | Ty::I16
                | Ty::I32
                | Ty::I64
                | Ty::U8
                | Ty::U16
                | Ty::U32
                | Ty::U64
                | Ty::Isize
                | Ty::Usize
                | Ty::IntLiteral { .. }
        )
    }

    #[must_use]
    pub(crate) fn hashset_lowering_type_key(&self) -> Option<HashSetLoweringTypeKey> {
        match self {
            Ty::IntLiteral { .. } | Ty::I64 => Some(HashSetLoweringTypeKey::I64),
            Ty::U64 => Some(HashSetLoweringTypeKey::U64),
            Ty::String => Some(HashSetLoweringTypeKey::String),
            _ => None,
        }
    }

    /// Check if this is an unsigned integer type.
    #[must_use]
    pub fn is_unsigned(&self) -> bool {
        matches!(self, Ty::U8 | Ty::U16 | Ty::U32 | Ty::U64 | Ty::Usize)
    }

    /// Check if this is a floating-point type.
    #[must_use]
    pub fn is_float(&self) -> bool {
        matches!(self, Ty::F32 | Ty::F64 | Ty::FloatLiteral(_))
    }

    /// Check if this is a primitive type.
    #[must_use]
    pub fn is_primitive(&self) -> bool {
        self.is_integer()
            || self.is_float()
            || matches!(self, Ty::Bool | Ty::Char | Ty::Unit | Ty::Duration)
    }

    /// Whether this value type contains a callable guarantee that erasure must preserve.
    #[must_use]
    pub fn contains_callable(&self) -> bool {
        matches!(self, Self::Function { .. } | Self::Closure { .. })
            || self.any_child(&Self::contains_callable)
    }

    /// The callable contract beneath its source-owned quantifiers.
    #[must_use]
    pub fn callable_body(&self) -> &Self {
        match self {
            Self::GenericCallable { callable, .. } => callable.callable_body(),
            _ => self,
        }
    }

    /// The callable contract, before instantiating any quantified binders.
    #[must_use]
    pub fn callable_signature(
        &self,
    ) -> Option<(
        crate::CallableCapabilities,
        &[crate::CallableParameter<Ty>],
        &Ty,
    )> {
        match self {
            Self::Function {
                capabilities,
                params,
                ret,
            }
            | Self::Closure {
                capabilities,
                params,
                ret,
                ..
            } => Some((*capabilities, params, ret)),
            Self::GenericCallable { callable, .. } => callable.callable_signature(),
            _ => None,
        }
    }

    /// Check if this type contains a specific type variable (occurs check).
    #[must_use]
    pub fn contains_var(&self, v: TypeVar) -> bool {
        if let Ty::Var(tv) | Ty::IntLiteral { var: tv, .. } | Ty::FloatLiteral(tv) = self {
            return *tv == v;
        }
        self.any_child(&|child| child.contains_var(v))
    }

    /// Substitute a single type variable with a replacement type.
    #[must_use]
    pub fn substitute(&self, var: TypeVar, replacement: &Ty) -> Ty {
        if let Ty::Var(tv) | Ty::IntLiteral { var: tv, .. } | Ty::FloatLiteral(tv) = self {
            if *tv == var {
                return replacement.clone();
            }
        }
        self.map_children(&mut |child| child.substitute(var, replacement))
    }

    /// Apply a full substitution to this type.
    #[must_use]
    pub fn apply_subst(&self, subst: &Substitution) -> Ty {
        if subst.is_empty() {
            return self.clone();
        }
        let end = subst.chain_end(self);
        if end.inference_var().is_some() {
            return end.clone();
        }
        end.map_children(&mut |child| child.apply_subst(subst))
    }

    /// The inference variable a variable or open literal stands for.
    fn inference_var(&self) -> Option<TypeVar> {
        match self {
            Ty::Var(var) | Ty::IntLiteral { var, .. } | Ty::FloatLiteral(var) => Some(*var),
            _ => None,
        }
    }

    /// Public counterpart to `map_children`: apply `f` to each child type
    /// and reconstruct the composite. Intended for cross-module walkers
    /// (e.g. the checker's projection-collapse) that need structural
    /// recursion without re-implementing every variant.
    #[must_use]
    pub fn map_children_pub(&self, f: &impl Fn(&Ty) -> Ty) -> Ty {
        self.map_children(&mut |child| f(child))
    }

    /// Apply a function to each child type, reconstructing the composite.
    /// Leaf types (primitives, Var, Error) return `self.clone()`.
    #[expect(
        clippy::too_many_lines,
        reason = "one exhaustive structural traversal of type variants"
    )]
    pub(crate) fn map_children(&self, f: &mut impl FnMut(&Ty) -> Ty) -> Ty {
        match self {
            Ty::Generator {
                yields,
                returns,
                producers,
            } => Ty::Generator {
                yields: Box::new(f(yields)),
                returns: Box::new(f(returns)),
                producers: producers
                    .iter()
                    .map(|producer| producer.map(&mut *f))
                    .collect(),
            },
            Ty::GenericCallable {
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
                                args: bound.args.iter().map(&mut *f).collect(),
                                assoc_bindings: bound
                                    .assoc_bindings
                                    .iter()
                                    .map(|(name, ty)| (name.clone(), f(ty)))
                                    .collect(),
                            })
                            .collect(),
                    })
                    .collect(),
                callable: Box::new(f(callable)),
            },
            Ty::Tuple(elems) => Ty::Tuple(elems.iter().map(&mut *f).collect()),
            Ty::Array(elem, size) => Ty::Array(Box::new(f(elem)), *size),
            Ty::Slice(elem) => Ty::Slice(Box::new(f(elem))),
            Ty::Named { head, args } => Ty::Named {
                head: *head,
                args: args.iter().map(&mut *f).collect(),
            },
            Ty::Function {
                capabilities,
                params,
                ret,
            } => Ty::Function {
                capabilities: *capabilities,
                params: params
                    .iter()
                    .map(|parameter| parameter.map(&mut *f))
                    .collect(),
                ret: Box::new(f(ret)),
            },
            Ty::Closure {
                capabilities,
                params,
                ret,
                captures,
                identity,
            } => Ty::Closure {
                capabilities: *capabilities,
                params: params
                    .iter()
                    .map(|parameter| parameter.map(&mut *f))
                    .collect(),
                ret: Box::new(f(ret)),
                captures: captures.iter().map(&mut *f).collect(),
                identity: identity.clone(),
            },
            Ty::Pointer {
                is_mutable,
                pointee,
            } => Ty::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(f(pointee)),
            },
            Ty::Borrow { pointee } => Ty::Borrow {
                pointee: Box::new(f(pointee)),
            },
            Ty::TraitObject { traits } => Ty::TraitObject {
                traits: traits
                    .iter()
                    .map(|bound| TraitObjectBound {
                        trait_name: bound.trait_name.clone(),
                        trait_id: bound.trait_id,
                        args: bound.args.iter().map(&mut *f).collect(),
                        assoc_bindings: bound
                            .assoc_bindings
                            .iter()
                            .map(|(name, ty)| (name.clone(), f(ty)))
                            .collect(),
                    })
                    .collect(),
            },
            Ty::Task(inner) => Ty::Task(Box::new(f(inner))),
            Ty::AssocType {
                base,
                trait_id,
                trait_name,
                trait_args,
                assoc_name,
            } => Ty::AssocType {
                base: Box::new(f(base)),
                trait_id: *trait_id,
                trait_name: trait_name.clone(),
                trait_args: trait_args.iter().map(&mut *f).collect(),
                assoc_name: assoc_name.clone(),
            },
            _ => self.clone(),
        }
    }

    /// How many types `self` is made of.
    pub(crate) fn size(&self) -> usize {
        let mut size = 0;
        let mut pending = vec![self];
        while let Some(ty) = pending.pop() {
            size += 1;
            ty.for_each_child(&mut |child| pending.push(child));
        }
        size
    }

    /// Visit direct children without cloning or rebuilding their type trees.
    pub(crate) fn for_each_child<'a>(&'a self, f: &mut impl FnMut(&'a Ty)) {
        let _ = self.try_for_each_child(&mut |child| {
            f(child);
            std::ops::ControlFlow::Continue(())
        });
    }

    fn try_for_each_child<'a>(
        &'a self,
        f: &mut impl FnMut(&'a Ty) -> std::ops::ControlFlow<()>,
    ) -> std::ops::ControlFlow<()> {
        match self {
            Ty::Generator {
                yields,
                returns,
                producers,
            } => {
                f(yields)?;
                f(returns)?;
                for (_, ty) in producers.iter().flat_map(|producer| &producer.arguments) {
                    f(ty)?;
                }
            }
            Ty::GenericCallable {
                parameters,
                callable,
            } => {
                f(callable)?;
                for bound in parameters.iter().flat_map(|parameter| &parameter.bounds) {
                    for child in bound
                        .args
                        .iter()
                        .chain(bound.assoc_bindings.iter().map(|(_, ty)| ty))
                    {
                        f(child)?;
                    }
                }
            }
            Ty::Tuple(children) | Ty::Named { args: children, .. } => {
                for child in children {
                    f(child)?;
                }
            }
            Ty::Array(child, _)
            | Ty::Slice(child)
            | Ty::Task(child)
            | Ty::Pointer { pointee: child, .. }
            | Ty::Borrow { pointee: child } => f(child)?,
            Ty::AssocType {
                base, trait_args, ..
            } => {
                f(base)?;
                for argument in trait_args {
                    f(argument)?;
                }
            }
            Ty::Function { params, ret, .. } => {
                for child in params {
                    f(&child.ty)?;
                }
                f(ret)?;
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                for child in params {
                    f(&child.ty)?;
                }
                f(ret)?;
                for child in captures {
                    f(child)?;
                }
            }
            Ty::TraitObject { traits } => {
                for bound in traits {
                    for child in bound
                        .args
                        .iter()
                        .chain(bound.assoc_bindings.iter().map(|(_, ty)| ty))
                    {
                        f(child)?;
                    }
                }
            }
            _ => {}
        }
        std::ops::ControlFlow::Continue(())
    }

    /// Check if any child type satisfies a predicate (boolean fold).
    pub(crate) fn any_child(&self, f: &impl Fn(&Ty) -> bool) -> bool {
        self.try_for_each_child(&mut |child| {
            if f(child) {
                std::ops::ControlFlow::Break(())
            } else {
                std::ops::ControlFlow::Continue(())
            }
        })
        .is_break()
    }

    /// Whether this type contains a resolved generic binder.
    #[must_use]
    pub fn has_type_parameters(&self) -> bool {
        if let Self::GenericCallable {
            parameters,
            callable,
        } = self
        {
            let bound = parameters
                .iter()
                .map(|parameter| (parameter.parameter, Self::Unit))
                .collect();
            return callable
                .substitute_type_params_parallel(&bound)
                .has_type_parameters()
                || parameters.iter().any(|parameter| {
                    parameter.bounds.iter().any(|bound_type| {
                        bound_type
                            .args
                            .iter()
                            .chain(bound_type.assoc_bindings.iter().map(|(_, ty)| ty))
                            .any(|ty| {
                                ty.substitute_type_params_parallel(&bound)
                                    .has_type_parameters()
                            })
                    })
                });
        }
        matches!(
            self,
            Ty::Named {
                head: TypeHead::Param(_),
                ..
            }
        ) || self.any_child(&Self::has_type_parameters)
    }

    /// Whether this type contains the selected generic binder.
    #[must_use]
    pub fn mentions_type_param(&self, parameter: ParamHead) -> bool {
        if matches!(self, Self::GenericCallable { parameters, .. } if parameters.iter().any(|bound| bound.parameter == parameter))
        {
            return false;
        }
        self.as_type_param(parameter)
            || self.any_child(&|child| child.mentions_type_param(parameter))
    }

    /// Substitute one declaration-owned generic parameter.
    #[must_use]
    pub fn substitute_type_param(&self, parameter: ParamHead, replacement: &Ty) -> Ty {
        if matches!(self, Self::GenericCallable { parameters, .. } if parameters.iter().any(|bound| bound.parameter == parameter))
        {
            return self.clone();
        }
        if self.as_type_param(parameter) {
            return replacement.clone();
        }
        self.map_children(&mut |child| child.substitute_type_param(parameter, replacement))
    }

    /// Substitute bound parameters simultaneously without rewriting replacements.
    #[must_use]
    pub fn substitute_type_params_parallel(&self, map: &HashMap<ParamHead, Ty>) -> Ty {
        if let Self::GenericCallable { parameters, .. } = self {
            let outer = map
                .iter()
                .filter(|(parameter, _)| {
                    !parameters
                        .iter()
                        .any(|bound| bound.parameter == **parameter)
                })
                .map(|(parameter, ty)| (*parameter, ty.clone()))
                .collect();
            return self.map_children(&mut |child| child.substitute_type_params_parallel(&outer));
        }
        if let Ty::Named {
            head: TypeHead::Param(parameter),
            args,
        } = self
        {
            if args.is_empty() {
                return map.get(parameter).cloned().unwrap_or_else(|| self.clone());
            }
        }
        self.map_children(&mut |child| child.substitute_type_params_parallel(map))
    }

    fn as_type_param(&self, parameter: ParamHead) -> bool {
        matches!(self, Ty::Named { head: TypeHead::Param(selected), args } if args.is_empty() && selected.id == parameter.id)
    }

    /// The generic binder spelled `spelling`.
    #[must_use]
    pub fn param(parameter: ParamHead) -> Ty {
        Ty::Named {
            head: TypeHead::param(parameter),
            args: Vec::new(),
        }
    }
}

/// User-facing type wrapper that preserves Hew numeric spellings.
#[derive(Debug)]
pub struct UserFacingTy<'a>(&'a Ty);

/// How a type renders an unresolved inference variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Spelling {
    /// Compiler-internal text: `?T<n>`, stable only within one check.
    Internal,
    /// Diagnostic text: `_`, the placeholder a programmer writes.
    Source,
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.render(f, Spelling::Internal)
    }
}

impl fmt::Display for UserFacingTy<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        source_spelling(&self.0.materialize_literal_defaults()).render(f, Spelling::Source)
    }
}

/// Rewrite a type into the spelling a programmer writes, for diagnostics only.
///
/// The `std.builtins` declarations are prelude-published, so their owner is
/// never written in source and printing it makes a diagnostic unusable as the
/// impl signature it asks for. `ActorError` additionally means
/// `ActorError<Never, Never>` when written bare, so trailing uninhabited
/// arguments are elided rather than shown as `ActorError<Never, Never>`.
fn source_spelling(ty: &Ty) -> Ty {
    let Ty::Named { head, args } = ty else {
        return ty.clone();
    };
    let mut args: Vec<Ty> = args.iter().map(source_spelling).collect();
    let never = crate::KnownDecl::Never.head();
    if *head == crate::KnownDecl::ActorError.head() {
        while matches!(args.last(), Some(Ty::Named { head, .. }) if *head == never) {
            args.pop();
        }
    }
    if *head == TypeHead::Builtin(BuiltinType::Result) {
        if let [member, Ty::Named { head, args }] = args.as_mut_slice() {
            if *head == crate::KnownDecl::StartError.head()
                && args.as_slice() == std::slice::from_ref(member)
            {
                args.clear();
            }
        }
    }
    let head = match *head {
        TypeHead::Nominal(nominal) => {
            let rendered = nominal.spelling.as_str();
            TypeHead::Nominal(NominalHead::new(
                nominal.id,
                rendered.strip_prefix("std.builtins.").unwrap_or(rendered),
            ))
        }
        other => other,
    };
    Ty::Named { head, args }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn substitution_snapshots_restore_nested_inference_and_isolate_forks() {
        let element = TypeVar(10);
        let collection = TypeVar(11);
        let mut subst = Substitution::new();
        let unresolved = Ty::option(Ty::Var(element));
        subst.insert(collection, &unresolved).unwrap();
        let outer = subst.snapshot();

        subst.insert(element, &Ty::I64).unwrap();
        let inner = subst.snapshot();
        subst.insert(collection, &Ty::String).unwrap();
        assert_eq!(subst.resolve(&Ty::Var(collection)), Ty::String);
        subst.restore(inner);
        assert_eq!(subst.resolve(&Ty::Var(collection)), Ty::option(Ty::I64));
        subst.restore(outer);
        assert_eq!(subst.resolve(&Ty::Var(collection)), unresolved);
        assert_eq!(subst.lookup(element), None);

        let mut fork = subst.clone();
        fork.insert(element, &Ty::String).unwrap();
        assert_eq!(fork.resolve(&Ty::Var(collection)), Ty::option(Ty::String));
        assert_eq!(subst.resolve(&Ty::Var(collection)), unresolved);
        let recursive = TypeVar(12);
        assert!(fork
            .insert(recursive, &Ty::option(Ty::Var(recursive)))
            .is_err());
        assert_eq!(fork.lookup(recursive), None);
        assert_eq!(fork.lookup(element), Some(&Ty::String));
    }

    #[test]
    fn monitor_ref_preserves_its_source_declaration_identity() {
        assert_eq!(
            Ty::monitor_ref(),
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::MonitorRef),
                args: vec![]
            }
        );
    }

    #[test]
    fn reserved_type_names_cover_every_bare_compiler_type_fragment() {
        for (_canonical, aliases) in PRIMITIVE_ALIASES {
            for &name in *aliases {
                if matches!(name, "()" | "!") {
                    continue;
                }
                assert!(
                    is_reserved_type_name(name),
                    "`{name}` should be a reserved primitive type name"
                );
            }
        }
        assert!(is_reserved_type_name(
            BuiltinType::CancellationToken.canonical_name()
        ));
        for &name in STRUCTURAL_ENCODER_HEADS {
            assert!(
                is_reserved_type_name(name),
                "`{name}` should be a reserved structural type head"
            );
        }
    }

    #[test]
    fn reserved_type_names_require_an_exact_match() {
        for name in [
            "Point",
            "Tuple",
            "MyString",
            "I64",
            "String",
            "Array",
            "CancellationTokens",
        ] {
            assert!(
                !is_reserved_type_name(name),
                "`{name}` should not be a reserved type name"
            );
        }
    }

    #[test]
    fn test_type_var_fresh() {
        let v1 = TypeVar::fresh();
        let v2 = TypeVar::fresh();
        assert_ne!(v1, v2);
    }

    #[test]
    fn test_is_numeric() {
        assert!(Ty::I32.is_numeric());
        assert!(Ty::F64.is_numeric());
        assert!(Ty::int_literal().is_numeric());
        assert!(Ty::float_literal().is_numeric());
        assert!(!Ty::Bool.is_numeric());
        assert!(!Ty::String.is_numeric());
    }

    #[test]
    fn test_borrow_substitute_type_param_recurses_through_pointee() {
        // `&T` with `T := string` must become `&string`.
        let borrow = Ty::Borrow {
            pointee: Box::new(Ty::param(crate::ParamHead::for_test("T"))),
        };

        let substituted =
            borrow.substitute_type_param(crate::ParamHead::for_test("T"), &Ty::String);

        assert_eq!(
            substituted,
            Ty::Borrow {
                pointee: Box::new(Ty::String),
            }
        );
    }

    #[test]
    fn test_has_inference_var() {
        let inferred = Ty::Var(TypeVar::fresh());
        let ty = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Tuple(vec![Ty::String, inferred.clone()])),
        };

        assert!(ty.has_inference_var());
        assert!(!Ty::result(Ty::I32, Ty::String).has_inference_var());
        assert!(inferred.has_inference_var());
    }

    #[test]
    fn test_display() {
        assert_eq!(format!("{}", Ty::I32), "i32");
        assert_eq!(
            format!(
                "{}",
                Ty::Function {
                    capabilities: crate::CallableCapabilities::default(),
                    params: vec![
                        crate::CallableParameter::borrowed(Ty::I32),
                        crate::CallableParameter::borrowed(Ty::Bool)
                    ],
                    ret: Box::new(Ty::String),
                }
            ),
            "fn(i32, bool) -> string"
        );
        assert_eq!(
            format!("{}", Ty::named_for_test("Vec", vec![Ty::I32])),
            "Vec<i32>"
        );
    }

    #[test]
    fn test_user_facing_display_uses_explicit_widths() {
        assert_eq!(Ty::I64.user_facing().to_string(), "i64");
        assert_eq!(Ty::F64.user_facing().to_string(), "f64");
    }

    #[test]
    fn test_user_facing_display_materializes_literal_kinds() {
        assert_eq!(Ty::int_literal().user_facing().to_string(), "i64");
        assert_eq!(Ty::float_literal().user_facing().to_string(), "f64");
    }

    #[test]
    fn test_canonical_lowering_name_rejects_literal_kinds() {
        assert_eq!(Ty::int_literal().canonical_lowering_name(), None);
        assert_eq!(Ty::float_literal().canonical_lowering_name(), None);
    }

    #[test]
    fn test_user_facing_display_formats_nested_types() {
        let ty = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter::borrowed(Ty::named_for_test("Vec", vec![Ty::I64])),
                crate::CallableParameter::borrowed(Ty::Tuple(vec![Ty::Bool, Ty::I64])),
            ],
            ret: Box::new(Ty::result(
                Ty::I64,
                Ty::named_for_test("HashMap", vec![Ty::String, Ty::I64]),
            )),
        };

        assert_eq!(
            ty.user_facing().to_string(),
            "fn(Vec<i64>, (bool, i64)) -> Result<i64, HashMap<string, i64>>"
        );
        assert_eq!(
            ty.to_string(),
            "fn(Vec<i64>, (bool, i64)) -> Result<i64, HashMap<string, i64>>"
        );
    }

    #[test]
    fn test_is_integer() {
        assert!(Ty::I8.is_integer());
        assert!(Ty::I16.is_integer());
        assert!(Ty::I32.is_integer());
        assert!(Ty::I64.is_integer());
        assert!(Ty::U8.is_integer());
        assert!(Ty::U16.is_integer());
        assert!(Ty::U32.is_integer());
        assert!(Ty::U64.is_integer());
        assert!(Ty::int_literal().is_integer());
        assert!(!Ty::F32.is_integer());
        assert!(!Ty::F64.is_integer());
        assert!(!Ty::Bool.is_integer());
    }

    #[test]
    fn test_is_float() {
        assert!(Ty::F32.is_float());
        assert!(Ty::F64.is_float());
        assert!(Ty::float_literal().is_float());
        assert!(!Ty::I32.is_float());
        assert!(!Ty::Bool.is_float());
    }

    #[test]
    fn test_materialize_literal_defaults() {
        let ty = Ty::Tuple(vec![
            Ty::int_literal(),
            Ty::named_for_test("Option", vec![Ty::float_literal()]),
        ]);
        assert_eq!(
            ty.materialize_literal_defaults(),
            Ty::Tuple(vec![Ty::I64, Ty::named_for_test("Option", vec![Ty::F64]),])
        );
    }

    #[test]
    fn test_display_option() {
        assert_eq!(format!("{}", Ty::option(Ty::I32)), "Option<i32>");
    }

    #[test]
    fn test_display_result() {
        assert_eq!(
            format!("{}", Ty::result(Ty::I32, Ty::String)),
            "Result<i32, string>"
        );
    }

    #[test]
    fn test_display_tuple() {
        assert_eq!(
            format!("{}", Ty::Tuple(vec![Ty::I32, Ty::Bool, Ty::String])),
            "(i32, bool, string)"
        );
    }

    #[test]
    fn test_display_empty_tuple() {
        assert_eq!(format!("{}", Ty::Tuple(vec![])), "()");
    }

    #[test]
    fn names_match_qualified_distinct_modules_never_match() {
        // Two distinct module-qualified names are distinct nominal types —
        // the cross-module identity guarantee under qualified-by-default.
        assert!(!Ty::names_match_qualified("mod_a.Reply", "mod_b.Reply"));
        assert!(!Ty::names_match_qualified("std.fs.Conn", "net.Conn"));
    }

    #[test]
    fn names_match_qualified_same_module_bare_and_qualified_match() {
        // A type's own bare spelling matches its `{module}.{name}` alias (the
        // same def), and a builtin handle matches its qualified carrier name.
        assert!(Ty::names_match_qualified("Reply", "mod_a.Reply"));
        assert!(Ty::names_match_qualified("mod_a.Reply", "Reply"));
        assert!(Ty::names_match_qualified("HashSet", "collections.HashSet"));
        assert!(Ty::names_match_qualified("Reply", "Reply"));
    }

    #[test]
    fn names_match_qualified_different_bare_suffix_never_matches() {
        assert!(!Ty::names_match_qualified("Reply", "Request"));
        assert!(!Ty::names_match_qualified("mod_a.Reply", "mod_a.Request"));
    }

    #[test]
    fn test_display_unit() {
        assert_eq!(format!("{}", Ty::Unit), "()");
    }

    #[test]
    fn test_display_never() {
        assert_eq!(format!("{}", Ty::Never), "!");
    }

    #[test]
    fn test_substitution_insert_rejects_direct_cycle() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();

        let result = subst.insert(v, &Ty::Var(v));

        assert!(matches!(
            result,
            Err(crate::unify::UnifyError::OccursCheck { var, .. }) if var == v
        ));
    }

    #[test]
    fn test_substitution_insert_rejects_indirect_cycle() {
        let mut subst = Substitution::new();
        let v1 = TypeVar::fresh();
        let v2 = TypeVar::fresh();

        subst.insert(v1, &Ty::Var(v2)).unwrap();
        let result = subst.insert(v2, &Ty::option(Ty::Var(v1)));

        assert!(matches!(
            result,
            Err(crate::unify::UnifyError::OccursCheck { var, .. }) if var == v2
        ));
    }

    #[test]
    fn test_substitution_resolves_a_long_chain() {
        let mut subst = Substitution::new();
        let vars: Vec<_> = (0..10_000).map(|_| TypeVar::fresh()).collect();
        for pair in vars.windows(2) {
            subst.insert(pair[0], &Ty::Var(pair[1])).unwrap();
        }
        subst.insert(vars[vars.len() - 1], &Ty::I32).unwrap();
        assert_eq!(
            subst.resolve(&Ty::option(Ty::Var(vars[0]))),
            Ty::option(Ty::I32)
        );
    }

    // --- substitute_type_params_parallel ---

    /// A generic binder: substitution replaces parameter heads only.
    fn named(n: &str) -> Ty {
        Ty::param(crate::ParamHead::for_test(n))
    }

    fn named_with_args(n: &str, args: Vec<Ty>) -> Ty {
        Ty::named_for_test(n, args)
    }

    #[test]
    fn substitution_distinguishes_same_spelled_declaration_parameters() {
        let first = ParamHead::new(
            crate::TypeParamId::new(crate::DefId::for_test("first"), 0),
            hew_parser::ast::Symbol::intern("T"),
        );
        let second = ParamHead::new(
            crate::TypeParamId::new(crate::DefId::for_test("second"), 0),
            hew_parser::ast::Symbol::intern("T"),
        );
        let renamed = ParamHead::new(first.id, hew_parser::ast::Symbol::intern("Renamed"));
        let input = Ty::Tuple(vec![Ty::param(first), Ty::param(second)]);
        assert_eq!(
            input.substitute_type_param(renamed, &Ty::I64),
            Ty::Tuple(vec![Ty::I64, Ty::param(second)]),
        );
    }

    #[test]
    fn swap_map_parallel_does_not_alias_params() {
        // Regression: sequential substitution of {A→i32, B→string} on
        // Named("Pair", [A, B]) produces Pair<i32, string> after first pass and
        // then, if A→i32 was already applied, the second pass over B→string
        // leaves B unchanged — or worse: a swap map {A→B, B→A} aliases both
        // params back to the same type.
        //
        // Parallel substitution must replace all leaves in one pass, so
        // Pair<A, B> under {A→B, B→A} becomes Pair<B, A>, not Pair<A, A>.
        let pair_a_b = named_with_args("Pair", vec![named("A"), named("B")]);
        let swap_map: HashMap<crate::ParamHead, Ty> = [
            (crate::ParamHead::for_test("A"), named("B")),
            (crate::ParamHead::for_test("B"), named("A")),
        ]
        .into_iter()
        .collect();

        let result = pair_a_b.substitute_type_params_parallel(&swap_map);

        assert_eq!(
            result,
            named_with_args("Pair", vec![named("B"), named("A")]),
            "swap map must produce Pair<B,A>, not Pair<A,A>"
        );
    }

    #[test]
    fn parallel_substitution_does_not_recurse_into_replacements() {
        // If A→B and the replacement B is itself a named param, the result
        // must stay as B — not chain through a further lookup for B.
        let ty = named("A");
        let map: HashMap<crate::ParamHead, Ty> = [
            (crate::ParamHead::for_test("A"), named("B")),
            (crate::ParamHead::for_test("B"), Ty::I64),
        ]
        .into_iter()
        .collect();

        // Parallel: A → lookup("A") = B, done. Sequential would then apply B→i64.
        let result = ty.substitute_type_params_parallel(&map);
        assert_eq!(result, named("B"), "parallel must not chain through B→i64");
    }

    #[test]
    fn type_head_ord_follows_identity_not_spelling() {
        let mut defs = crate::DefTable::new();
        let zzz_id = defs.mint_nominal_for_test("zzz");
        let aaa_id = defs.mint_nominal_for_test("aaa");
        assert!(
            zzz_id.declaration().index_u32() < aaa_id.declaration().index_u32(),
            "test requires zzz to be minted before aaa"
        );

        let zzz = TypeHead::Nominal(NominalHead::new(zzz_id, "zzz"));
        let aaa = TypeHead::Nominal(NominalHead::new(aaa_id, "aaa"));
        let zzz_aliased = TypeHead::Nominal(NominalHead::new(zzz_id, "alias.zzz"));

        assert_eq!(
            zzz.cmp(&aaa),
            std::cmp::Ordering::Less,
            "TypeHead::Ord must follow minted identity order rather than display spelling"
        );
        assert_eq!(zzz, zzz_aliased);
        assert_eq!(
            zzz.cmp(&zzz_aliased),
            std::cmp::Ordering::Equal,
            "TypeHead::Ord must agree with Eq across different display spellings of one declaration"
        );

        let set = std::collections::BTreeSet::from([aaa, zzz]);
        assert!(
            set.contains(&zzz_aliased),
            "BTreeSet lookup must find a head under an alternate display spelling of the same NominalId"
        );
        assert_eq!(set.into_iter().collect::<Vec<_>>(), vec![zzz, aaa]);
    }
}
