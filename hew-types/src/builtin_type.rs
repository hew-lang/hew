//! Compiler-known named type discriminator.
//!
//! `BuiltinType` is the neutral, checker-owned identity for named builtins.
//! The only string-to-builtin lookup lives in this module; dispatch sites
//! should consume the enum carried on `Ty::Named` instead of comparing names.

use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum BuiltinType {
    /// Exact shipped `std::encoding::json::Value`, owning a boxed serde tree.
    JsonValue,
    /// Exact shipped `std::encoding::yaml::Value`.
    /// Runtime values own an Arc-backed serde tree handle.
    YamlValue,
    /// Exact shipped `std::encoding::toml::Value`, owning a boxed TOML tree.
    TomlValue,
    Option,
    Result,
    Vec,
    HashMap,
    HashSet,
    /// Compiler-synthesised owned snapshot cursor for `Vec<T>` iteration.
    VecIter,
    /// Standard-library snapshot cursor for `HashMap<K, V>`.
    HashMapIter,
    Task,
    /// Compiler-only owned completion operation; its argument is the checked result.
    ActorCall,
    Generator,
    Range,
    Rc,
    Weak,
    Stream,
    Sink,
    /// `SupervisorPool<S, T>` — compiler-produced view of pool `T` owned by
    /// supervisor `S`. Runtime representation is `{ actor handle, i64 pool_key }`.
    SupervisorPool,
    /// The handle of a declared actor: `Ty::Named { name: "Orders", args, builtin:
    /// Some(ActorHandle) }` is the type written `Orders` in source. An actor is
    /// the type of its handle (D489), so the actor's own name and type arguments
    /// ride the `Named` carrier and there is no separate pid spelling. Runtime
    /// representation is one opaque pointer word (`*mut HewActor`).
    ActorHandle,
    NodeId,
    Location,
    HewActor,
    BoxedActor,
    ActorState,
    MachineState,
    /// The handle of an anonymous actor, written `actor(M) -> R` and produced by
    /// `actor |m: M| -> R { .. }`. It mirrors an `fn` type: message in, reply out.
    /// `handle_family = ActorPid`, so no pipe surface (`.recv()`, `.finish()`)
    /// is ever exposed on an actor handle. Lowers to `*mut HewLambdaActorHandle`; a call on it reaches the
    /// anonymous actor's one handler through the ordinary actor ask path.
    ActorFn,
    CrashInfo,
    CrashAction,
    /// `std/failure.hew::CrashNotification { target: DownTarget, kind: CrashKind }`.
    /// The typed payload a linked actor's `#[on(link)]` hook receives.
    CrashNotification,
    /// `std/failure.hew::CrashKind { Fault; HeapExceeded; PartitionDetected }`.
    /// The crash class delivered in a `CrashNotification`.
    CrashKind,
    /// `std/link_monitor.hew::MonitorId { value: u64 }`.
    MonitorId,
    /// `std/failure.hew::DownTarget`.
    DownTarget,
    /// `std/link_monitor.hew::DownReason`.
    DownReason,
    /// Canonical payload accepted by `#[on(down)]`.
    DownNotification,
    SendError,
    NodeError,
    LookupError,
    RegisterError,
    LinkError,
    MonitorRef,
    Iterator,
    Unit,
    Duration,
    /// `instant` — a monotonic timestamp in nanoseconds. ABI-identical to a
    /// bare `i64` (the runtime's `hew_instant_*` symbols take/return `i64`),
    /// so it lowers to `ResolvedTy::I64` at the MIR boundary. Kept distinct in
    /// the checker only so `instant::now()` / `.elapsed()` / `.duration_since()`
    /// dispatch to the `impl instant` block rather than the integer methods.
    Instant,
    /// A normalized Unix wall-clock moment, distinct from a monotonic instant.
    Timestamp,
    Trap,
    CancellationToken,
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
    Isize,
    Usize,
    F32,
    F64,
    Bool,
    Char,
    String,
    Bytes,
}

/// One constructor variant registered by a compiler-known generic enum.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinEnumVariant {
    pub name: &'static str,
    /// Payload fields select type arguments from the owning declaration.
    pub payload_type_args: &'static [usize],
}

/// Declaration shape shared by checker constructors and semantic instances.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinGenericEnum {
    pub type_params: &'static [&'static str],
    pub variants: &'static [BuiltinEnumVariant],
}

const OPTION_VARIANTS: &[BuiltinEnumVariant] = &[
    BuiltinEnumVariant {
        name: "Some",
        payload_type_args: &[0],
    },
    BuiltinEnumVariant {
        name: "None",
        payload_type_args: &[],
    },
];

const RESULT_VARIANTS: &[BuiltinEnumVariant] = &[
    BuiltinEnumVariant {
        name: "Ok",
        payload_type_args: &[0],
    },
    BuiltinEnumVariant {
        name: "Err",
        payload_type_args: &[1],
    },
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinTypeInfo {
    pub kind: BuiltinType,
    pub canonical_name: &'static str,
    pub marker: BuiltinTypeMarker,
    pub close_method: Option<&'static str>,
    pub handle_family: Option<BuiltinHandleFamily>,
    pub arity: usize,
    pub roles: &'static [BuiltinTypeRole],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum BuiltinTypeMarker {
    None,
    BitCopy,
    Resource,
    Linear,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum BuiltinHandleFamily {
    ActorPid,
    ActorRuntime,
    ActorState,
    MachineState,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum BuiltinTypeRole {
    ActorDispatchLocal,
    SupervisorHandle,
    WasmNativeOnlyHandle,
    ActorStatePayload,
    MachineStatePayload,
    CrashInfoPayload,
}

macro_rules! builtin_types {
    ($($variant:ident => $canonical:literal),* $(,)?) => {
        const BUILTIN_TYPES: &[BuiltinTypeInfo] = &[
            $(
                BuiltinTypeInfo {
                    kind: BuiltinType::$variant,
                    canonical_name: $canonical,
                    marker: BuiltinType::$variant.marker(),
                    close_method: BuiltinType::$variant.close_method(),
                    handle_family: BuiltinType::$variant.handle_family(),
                    arity: BuiltinType::$variant.arity(),
                    roles: BuiltinType::$variant.roles(),
                },
            )*
        ];

        impl BuiltinType {
            #[must_use]
            pub const fn canonical_name(self) -> &'static str {
                match self {
                    $(Self::$variant => $canonical),*
                }
            }
        }
    };
}

builtin_types! {
    JsonValue => "std.encoding.json.Value",
    YamlValue => "std.encoding.yaml.Value",
    TomlValue => "std.encoding.toml.Value",
    Option => "Option",
    Result => "Result",
    Vec => "Vec",
    HashMap => "HashMap",
    HashSet => "HashSet",
    VecIter => "VecIter",
    HashMapIter => "HashMapIter",
    Task => "Task",
    ActorCall => "__ActorCall",
    Generator => "Generator",
    Range => "Range",
    Rc => "Rc",
    Weak => "Weak",
    Stream => "Stream",
    Sink => "Sink",
    SupervisorPool => "SupervisorPool",
    ActorHandle => "ActorHandle",
    NodeId => "NodeId",
    Location => "Location",
    HewActor => "HewActor",
    BoxedActor => "BoxedActor",
    ActorState => "ActorState",
    MachineState => "MachineState",
    ActorFn => "ActorFn",
    CrashInfo => "CrashInfo",
    CrashAction => "CrashAction",
    CrashNotification => "CrashNotification",
    CrashKind => "CrashKind",
    MonitorId => "MonitorId",
    DownTarget => "DownTarget",
    DownReason => "DownReason",
    DownNotification => "DownNotification",
    SendError => "SendError",
    NodeError => "NodeError",
    LookupError => "LookupError",
    RegisterError => "RegisterError",
    LinkError => "LinkError",
    MonitorRef => "MonitorRef",
    Iterator => "Iterator",
    Unit => "Unit",
    Duration => "duration",
    Instant => "instant",
    Timestamp => "timestamp",
    Trap => "Trap",
    CancellationToken => "CancellationToken",
    I8 => "i8",
    I16 => "i16",
    I32 => "i32",
    I64 => "i64",
    U8 => "u8",
    U16 => "u16",
    U32 => "u32",
    U64 => "u64",
    Isize => "isize",
    Usize => "usize",
    F32 => "f32",
    F64 => "f64",
    Bool => "bool",
    Char => "char",
    String => "string",
    Bytes => "bytes",
}

impl BuiltinType {
    /// Identify an encoding declaration after the caller has proved that its
    /// owner is the selected shipped source. Import bindings and catalogue
    /// lookup alone cannot grant this identity.
    pub(crate) fn from_encoding_value_source(owner: &str, leaf: &str) -> Option<Self> {
        match (owner, leaf) {
            ("std.encoding.json", "Value") => Some(Self::JsonValue),
            ("std.encoding.yaml", "Value") => Some(Self::YamlValue),
            ("std.encoding.toml", "Value") => Some(Self::TomlValue),
            _ => None,
        }
    }

    /// Whether this discriminator names one of the built-in scalar or byte-buffer
    /// primitive types (`i8`..`bool`, `char`, `string`, `bytes`).
    #[must_use]
    pub const fn is_primitive(self) -> bool {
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
                | Self::F32
                | Self::F64
                | Self::Bool
                | Self::Char
                | Self::String
                | Self::Bytes
        )
    }

    /// Whether this discriminator owns a format-specific boxed value tree.
    #[must_use]
    pub const fn is_encoding_value(self) -> bool {
        matches!(self, Self::JsonValue | Self::YamlValue | Self::TomlValue)
    }

    /// Look up a constructor variant registered for this generic builtin enum.
    #[must_use]
    pub fn enum_variant(self, name: &str) -> Option<&'static BuiltinEnumVariant> {
        self.generic_enum()?
            .variants
            .iter()
            .find(|variant| variant.name == name)
    }

    /// Canonical generic enum declaration selected by its builtin identity.
    #[must_use]
    pub const fn generic_enum(self) -> Option<BuiltinGenericEnum> {
        match self {
            Self::Option => Some(BuiltinGenericEnum {
                type_params: &["T"],
                variants: OPTION_VARIANTS,
            }),
            Self::Result => Some(BuiltinGenericEnum {
                type_params: &["T", "E"],
                variants: RESULT_VARIANTS,
            }),
            _ => None,
        }
    }

    /// Whether cloning this builtin duplicates only its outer handle and treats
    /// type arguments as protocol/identity tags rather than stored payloads.
    ///
    /// This is the shared checker/MIR authority for the affine-marker walk.
    /// Actor references are bit-copied and `Rc`/`Weak` retain their shared
    /// allocation; none recursively clones a resource-bearing type argument.
    /// Both pipe halves are deliberately absent - see [`Self::is_pipe_half`].
    #[must_use]
    pub const fn is_affine_clone_terminal(self) -> bool {
        matches!(
            self,
            Self::ActorHandle | Self::ActorFn | Self::HewActor | Self::Rc | Self::Weak
        )
    }

    /// Whether this builtin is one half of a pipe.
    ///
    /// Both halves are affine. A `Sink` gains a producer only through
    /// `sink.clone()` on the handle itself, which retains the pipe's handle
    /// count; a `Stream` has one consumer. No structural recipe - record,
    /// tuple, `Option`, `Result` or collection - duplicates either, so a
    /// composite holding a pipe half has no copy operation. This is the one
    /// predicate every affine-pipe-half refusal reads.
    #[must_use]
    pub const fn is_pipe_half(self) -> bool {
        matches!(self, Self::Sink | Self::Stream)
    }

    /// Whether a value of this builtin type transfers SOLE ownership when it
    /// crosses an actor message boundary (ask argument, tell argument, spawn
    /// argument, `Sink::send` payload).
    ///
    /// The mailbox hand-off moves the value out of the caller frame and mints
    /// the delivered copy a scope-exit owner in the handler, so a transferring
    /// argument consumes the caller's binding.
    ///
    /// The exclusions are exactly the NON-OWNING actor references: `ActorHandle`
    /// and its raw runtime word `HewActor` (the pointer `ActorHandle<T>` lowers
    /// to). A pid's drop frees nothing — it is a by-value reference snapshot —
    /// so sending one must leave the sender's handle live, or every supervisor
    /// that hands one child's pid to two peers stops compiling.
    ///
    /// Everything else with a release contract transfers, including handles
    /// that merely LOOK like references:
    ///
    /// * `ActorFn` — a refcounted wrapper. The runtime
    ///   exposes `hew_lambda_actor_clone`, which allocates a distinct owning
    ///   wrapper precisely because a plain address copy is unsafe; two owners
    ///   of one wrapper release it twice (observed: SIGSEGV).
    /// * `MonitorRef` — a `#[resource]` standing for an ACTIVE registration
    ///   whose `close` demonitors. Two owners means one cancels the other's
    ///   registration.
    /// * `BoxedActor` — carries its own release contract.
    ///
    /// Sharing a transferring handle is still expressible: through the
    /// runtime's explicit clone, which mints a second owner, never through a
    /// silent address copy.
    ///
    /// This is the SINGLE list; both the env checker
    /// (`enforce_actor_boundary_send`) and HIR intent stamping read it, so the
    /// two ownership authorities cannot drift apart.
    #[must_use]
    pub const fn transfers_ownership_across_actor_boundary(self) -> bool {
        matches!(
            self,
            Self::Stream
                | Self::Sink
                | Self::Generator
                | Self::CancellationToken
                | Self::ActorFn
                | Self::BoxedActor
                | Self::MonitorRef
        )
    }

    #[must_use]
    pub const fn marker(self) -> BuiltinTypeMarker {
        match self {
            Self::ActorCall
            | Self::Sink
            | Self::Stream
            | Self::HewActor
            | Self::BoxedActor
            | Self::ActorFn
            | Self::CancellationToken
            | Self::MonitorRef
            // The runtime marker differs from the value-class decision for actor
            // handles and for the pool view that carries one.
            | Self::ActorHandle
            | Self::SupervisorPool => BuiltinTypeMarker::Resource,
            Self::NodeId
            | Self::Location
            | Self::MonitorId
            | Self::DownTarget
            | Self::DownReason
            | Self::DownNotification
            // the class table's scalar and std-enum rows: each is a scalar or an enum
            // whose variants are unit or carry `BitCopy` payloads, so the
            // marker and the class table agree by construction rather than by
            // a recorded exception.
            | Self::Instant
            | Self::Timestamp
            | Self::Unit
            | Self::Duration
            | Self::Range
            | Self::Trap
            | Self::CrashAction
            | Self::CrashKind
            | Self::SendError
            | Self::NodeError
            | Self::LookupError
            | Self::RegisterError
            | Self::LinkError
            | Self::I8
            | Self::I16
            | Self::I32
            | Self::I64
            | Self::U8
            | Self::U16
            | Self::U32
            | Self::U64
            | Self::Isize
            | Self::Usize
            | Self::F32
            | Self::F64
            | Self::Bool
            | Self::Char => BuiltinTypeMarker::BitCopy,
            Self::ActorState | Self::MachineState => BuiltinTypeMarker::Linear,
            // `CrashInfo` carries an owned `message: string` (M-5), so it is no
            // longer a `BitCopy` aggregate. `None` lets the owned-aggregate
            // record machinery classify it as `CowValue` (field-wise clone/drop
            // via `__hew_record_{clone,drop}_inplace_CrashInfo`) rather than
            // forcing a marker-driven `BitCopy`.
            _ => BuiltinTypeMarker::None,
        }
    }

    #[must_use]
    pub const fn close_method(self) -> Option<&'static str> {
        match self {
            Self::Sink
            | Self::Stream
            | Self::HewActor
            | Self::BoxedActor
            | Self::ActorFn
            | Self::MonitorRef => Some("close"),
            Self::CancellationToken => Some("release"),
            _ => None,
        }
    }

    /// Whether this builtin's value class is the aggregate rule over its own
    /// std declaration rather than a flat row.
    ///
    /// This is the single authority consulted by `value_class::classify`.
    /// Cursor records (`VecIter`, `HashMapIter`) and owned lifecycle records
    /// (`CrashInfo`, `CrashNotification`) take their class and clone strategy
    /// from their declared fields, so a bare spelling without a declaration
    /// fails closed.
    #[must_use]
    pub const fn classifies_by_declaration(self) -> bool {
        matches!(
            self,
            Self::VecIter | Self::HashMapIter | Self::CrashInfo | Self::CrashNotification
        )
    }

    /// Whether this is a stdlib declaration whose ABI identity is known to the
    /// compiler but whose lexical authority and field/variant layout remain
    /// source-owned. Such a type is never admitted by its bare catalogue name:
    /// a named/glob/aliased import must publish that spelling, or the program
    /// must use the imported owner's qualified spelling. The no-search-path
    /// inline-test bootstrap is the sole prelude exception.
    #[must_use]
    pub const fn requires_source_import(self) -> bool {
        matches!(
            self,
            Self::CrashInfo
                | Self::CrashAction
                | Self::CrashNotification
                | Self::CrashKind
                | Self::MonitorId
                | Self::DownTarget
                | Self::DownReason
                | Self::DownNotification
                | Self::MonitorRef
        )
    }

    #[must_use]
    pub const fn handle_family(self) -> Option<BuiltinHandleFamily> {
        match self {
            Self::ActorHandle | Self::ActorFn => Some(BuiltinHandleFamily::ActorPid),
            Self::HewActor | Self::BoxedActor => Some(BuiltinHandleFamily::ActorRuntime),
            Self::ActorState => Some(BuiltinHandleFamily::ActorState),
            Self::MachineState => Some(BuiltinHandleFamily::MachineState),
            _ => None,
        }
    }

    #[must_use]
    pub const fn arity(self) -> usize {
        match self {
            Self::Option
            | Self::Vec
            | Self::VecIter
            | Self::HashSet
            | Self::Task
            | Self::ActorCall
            | Self::Generator
            | Self::Range
            | Self::Rc
            | Self::Weak
            | Self::Stream
            | Self::Sink
            | Self::ActorState
            | Self::MachineState => 1,
            Self::Result
            | Self::HashMap
            | Self::HashMapIter
            | Self::SupervisorPool
            | Self::ActorFn => 2,
            Self::JsonValue
            | Self::YamlValue
            | Self::TomlValue
            | Self::HewActor
            | Self::BoxedActor
            | Self::NodeId
            | Self::Location
            | Self::CrashInfo
            | Self::CrashAction
            | Self::CrashNotification
            | Self::CrashKind
            | Self::MonitorId
            | Self::DownTarget
            | Self::DownReason
            | Self::DownNotification
            | Self::SendError
            | Self::NodeError
            | Self::LookupError
            | Self::RegisterError
            | Self::LinkError
            | Self::MonitorRef
            | Self::Iterator
            | Self::Unit
            | Self::Duration
            | Self::Instant
            | Self::Timestamp
            | Self::Trap
            | Self::CancellationToken
            | Self::I8
            | Self::I16
            | Self::I32
            | Self::I64
            | Self::U8
            | Self::U16
            | Self::U32
            | Self::U64
            | Self::Isize
            | Self::Usize
            | Self::F32
            | Self::F64
            | Self::Bool
            | Self::Char
            | Self::String
            | Self::Bytes
            // An actor handle carries the actor declaration's own type
            // arguments, so it has no fixed builtin arity.
            | Self::ActorHandle => 0,
        }
    }

    #[must_use]
    pub const fn roles(self) -> &'static [BuiltinTypeRole] {
        match self {
            Self::ActorFn => &[BuiltinTypeRole::ActorDispatchLocal],
            Self::ActorHandle => &[
                BuiltinTypeRole::ActorDispatchLocal,
                BuiltinTypeRole::SupervisorHandle,
            ],
            Self::HewActor | Self::BoxedActor => &[BuiltinTypeRole::WasmNativeOnlyHandle],
            Self::ActorState => &[BuiltinTypeRole::ActorStatePayload],
            Self::MachineState => &[BuiltinTypeRole::MachineStatePayload],
            Self::CrashInfo => &[BuiltinTypeRole::CrashInfoPayload],
            _ => &[],
        }
    }

    #[must_use]
    pub fn has_role(self, role: BuiltinTypeRole) -> bool {
        self.roles().contains(&role)
    }

    /// The module whose source declares this builtin, where the catalog renders
    /// it under a bare spelling a user declaration may also claim.
    ///
    /// The pipe halves are the case: `canonical_name` presents them as
    /// `Stream` / `Sink`, so a diagnostic that must tell the substrate handle
    /// apart from a same-named user type names this owner.
    #[must_use]
    pub const fn source_declaration_path(self) -> Option<&'static str> {
        match self {
            Self::Stream | Self::Sink => Some("std.stream"),
            _ => None,
        }
    }

    /// The canonical path of the std declaration a lifecycle builtin is,
    /// when it is one (`std.failure.CrashInfo`).
    #[must_use]
    pub const fn source_owned_path(self) -> Option<&'static str> {
        match self {
            Self::Timestamp => Some("std.builtins.timestamp"),
            Self::CrashInfo => Some("std.failure.CrashInfo"),
            Self::CrashAction => Some("std.failure.CrashAction"),
            Self::CrashNotification => Some("std.failure.CrashNotification"),
            Self::CrashKind => Some("std.failure.CrashKind"),
            Self::MonitorId => Some("std.link_monitor.MonitorId"),
            Self::DownTarget => Some("std.failure.DownTarget"),
            Self::DownReason => Some("std.link_monitor.DownReason"),
            Self::DownNotification => Some("std.link_monitor.DownNotification"),
            Self::MonitorRef => Some("std.link_monitor.MonitorRef"),
            _ => None,
        }
    }

    /// The builtin a std source declaration at `path` is: the lifecycle
    /// records, the identity-carrier stubs, the pipe halves and the generated
    /// monomorphic enums are each one declaration and one builtin.
    #[must_use]
    pub fn from_source_declaration(path: &str) -> Option<Self> {
        if !path.contains('.') {
            return None;
        }
        lookup_builtin_type(path)
            .or_else(|| {
                builtin_types()
                    .iter()
                    .find(|info| info.kind.source_owned_path() == Some(path))
                    .map(|info| info.kind)
            })
            .filter(|builtin| !builtin.is_encoding_value())
    }

    #[must_use]
    pub const fn is_collection(self) -> bool {
        matches!(self, Self::Vec | Self::HashMap | Self::HashSet)
    }

    /// Whether a value of this builtin has a structural rendering under
    /// `f"{v:?}"`.
    ///
    /// A shipped record or enum renders through its own declared fields, and
    /// the two admitted collections render through their borrowed element
    /// walks. A runtime handle, cursor, task or substrate carrier has no
    /// structure to spell, so `:?` on one is refused at the source.
    #[must_use]
    pub const fn renders_structurally(self) -> bool {
        matches!(
            self,
            Self::Option
                | Self::Result
                | Self::Vec
                | Self::HashMap
                | Self::Unit
                | Self::CrashInfo
                | Self::CrashAction
                | Self::CrashKind
                | Self::CrashNotification
                | Self::MonitorId
                | Self::DownTarget
                | Self::DownReason
                | Self::DownNotification
                | Self::SendError
                | Self::NodeError
                | Self::LookupError
                | Self::RegisterError
                | Self::LinkError
        )
    }

    #[must_use]
    pub const fn is_substrate_handle(self) -> bool {
        matches!(self, Self::Sink | Self::Stream)
    }

    /// True when the builtin's complete value ABI is one opaque pointer word.
    ///
    /// This is codegen representation authority, not an ownership or source-
    /// level handle classification. `Location` and `SupervisorPool<S, T>`
    /// are inline aggregates. Consumers must use this
    /// discriminator instead of presentation names so renamed builtin spellings
    /// retain their ABI and same-spelling user nominals cannot acquire it.
    #[must_use]
    pub const fn lowers_as_opaque_pointer_abi(self) -> bool {
        matches!(
            self,
            Self::Vec
                | Self::HashMap
                | Self::HashSet
                | Self::Rc
                | Self::Weak
                | Self::Stream
                | Self::Sink
                | Self::ActorHandle
                | Self::ActorFn
                | Self::Generator
        )
    }
}

#[must_use]
pub const fn builtin_types() -> &'static [BuiltinTypeInfo] {
    BUILTIN_TYPES
}

#[must_use]
pub fn lookup_builtin_type(name: &str) -> Option<BuiltinType> {
    match name {
        "stream.Stream" | "std.stream.Stream" => return Some(BuiltinType::Stream),
        "stream.Sink" | "std.stream.Sink" => return Some(BuiltinType::Sink),
        "link_monitor.MonitorRef" | "std.link_monitor.MonitorRef" => {
            return Some(BuiltinType::MonitorRef);
        }
        // The identity carriers' bodyless surface stubs in `std/builtins.hew`
        // name the carriers themselves.
        "std.builtins.timestamp" => return Some(BuiltinType::Timestamp),
        "std.builtins.NodeId" => return Some(BuiltinType::NodeId),
        "std.builtins.Location" => return Some(BuiltinType::Location),
        _ => {}
    }
    if let Some(kind) = builtin_types()
        .iter()
        .find(|info| info.canonical_name == name && !info.kind.is_encoding_value())
        .map(|info| info.kind)
    {
        return Some(kind);
    }
    let generated = crate::builtin_enums::monomorphic_builtin_enum(name)?;
    (name == generated.canonical_name)
        .then(|| {
            builtin_types()
                .iter()
                .find(|info| info.canonical_name == generated.name)
                .map(|info| info.kind)
        })
        .flatten()
}

/// Test an associated-item key through the builtin discriminator carried by
/// its canonical owner, rather than comparing the rendered qualified key.
#[must_use]
pub fn has_builtin_associated_item_identity(
    identity: &str,
    builtin: BuiltinType,
    member: &str,
) -> bool {
    identity
        .rsplit_once("::")
        .is_some_and(|(owner, leaf)| leaf == member && lookup_builtin_type(owner) == Some(builtin))
}

/// One stdlib module that declares source-imported lifecycle types.
///
/// `binding` is the module binding the owner is written as in Hew source
/// (`import std::failure` binds `failure`), and is also the short owner
/// spelling that survives in older internal facts.
#[derive(Debug)]
pub struct SourceOwnedLifecycleOwner {
    /// The canonical declaration owner (`std.failure`).
    pub canonical_path: &'static str,
    /// The module binding the owner is written as (`failure`).
    pub binding: &'static str,
    /// The closed set of lifecycle builtins this module declares.
    pub declares: &'static [BuiltinType],
}

/// The two lifecycle owners, and every declaration each one owns.
///
/// This is the SINGLE authority. The owner set was previously restated in the
/// checker's identity ladder, in this module's membership match, and in MIR's
/// synthetic-hook layout catalog; three copies of a closed set drift silently
/// when a declaration moves. Every consumer reads this table, and
/// `every_source_import_builtin_has_exactly_one_owner` proves the table stays
/// total against the builtin catalog.
pub const SOURCE_OWNED_LIFECYCLE_OWNERS: &[SourceOwnedLifecycleOwner] = &[
    SourceOwnedLifecycleOwner {
        canonical_path: "std.failure",
        binding: "failure",
        declares: &[
            BuiltinType::CrashInfo,
            BuiltinType::CrashAction,
            BuiltinType::CrashNotification,
            BuiltinType::CrashKind,
        ],
    },
    SourceOwnedLifecycleOwner {
        canonical_path: "std.link_monitor",
        binding: "link_monitor",
        declares: &[
            BuiltinType::MonitorId,
            BuiltinType::DownTarget,
            BuiltinType::DownReason,
            BuiltinType::DownNotification,
            BuiltinType::MonitorRef,
        ],
    },
];

/// The lifecycle owner a qualified spelling names, plus the leaf it qualifies.
///
/// Both the canonical path (`std.failure.CrashKind`) and the short binding
/// form (`failure.CrashKind` — retained only for reading older internal facts)
/// resolve to the same owner. A deeper path or an unknown owner returns `None`.
#[must_use]
pub fn source_owned_lifecycle_owner(
    name: &str,
) -> Option<(&'static SourceOwnedLifecycleOwner, &str)> {
    SOURCE_OWNED_LIFECYCLE_OWNERS.iter().find_map(|owner| {
        [owner.canonical_path, owner.binding]
            .into_iter()
            .find_map(|prefix| name.strip_prefix(prefix)?.strip_prefix('.'))
            .filter(|leaf| !leaf.contains('.'))
            .map(|leaf| (owner, leaf))
    })
}

/// Look up a source-owned lifecycle builtin by either its bare name or its
/// canonical source identity (`std.failure.CrashNotification`, for example).
///
/// This is deliberately narrower than [`lookup_builtin_type`]: callers use it
/// to enforce source import authority, not to make arbitrary catalog names
/// globally visible.
#[must_use]
pub fn lookup_source_owned_lifecycle_type(name: &str) -> Option<BuiltinType> {
    let (owner, bare) = match source_owned_lifecycle_owner(name) {
        Some((owner, bare)) => (Some(owner), bare),
        None if name.contains('.') => return None,
        None => (None, name),
    };
    let builtin = lookup_builtin_type(bare)?;
    builtin
        .requires_source_import()
        .then_some(builtin)
        .filter(|_| owner.is_none_or(|owner| owner.declares.contains(&builtin)))
}

/// The canonical source identity of a builtin whose owner declares it, such as
/// `std.failure.CrashInfo`. A builtin no owner declares has none.
#[must_use]
pub fn canonical_source_owned_lifecycle_name(builtin: BuiltinType) -> Option<String> {
    SOURCE_OWNED_LIFECYCLE_OWNERS
        .iter()
        .find(|owner| owner.declares.contains(&builtin))
        .map(|owner| format!("{}.{}", owner.canonical_path, builtin.canonical_name()))
}

/// Whether `name` and `builtin` jointly identify an exact source-owned
/// lifecycle declaration. Bare or foreign same-leaf spellings never pass.
#[must_use]
pub fn has_exact_source_owned_lifecycle_identity(name: &str, builtin: Option<BuiltinType>) -> bool {
    name.contains('.') && builtin.is_some() && lookup_source_owned_lifecycle_type(name) == builtin
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_source_import_builtin_has_exactly_one_owner() {
        // The owner table and `requires_source_import` are two statements of
        // one closed set. Adding a lifecycle builtin to the catalog without
        // naming its declaring module leaves it owner-less: the qualified
        // spelling then resolves through no owner and every downstream layout
        // and scope gate reads a different answer than the checker.
        for info in builtin_types()
            .iter()
            .filter(|i| i.kind.requires_source_import())
        {
            let owners: Vec<_> = SOURCE_OWNED_LIFECYCLE_OWNERS
                .iter()
                .filter(|owner| owner.declares.contains(&info.kind))
                .map(|owner| owner.canonical_path)
                .collect();
            assert_eq!(
                owners.len(),
                1,
                "`{}` requires a source import but is declared by {owners:?}",
                info.canonical_name
            );
        }
        for owner in SOURCE_OWNED_LIFECYCLE_OWNERS {
            for declared in owner.declares {
                assert!(
                    declared.requires_source_import(),
                    "`{}` is listed under `{}` but does not require a source import",
                    declared.canonical_name(),
                    owner.canonical_path
                );
            }
        }
    }

    #[test]
    fn lookup_covers_registered_builtins() {
        for info in builtin_types() {
            assert_eq!(
                lookup_builtin_type(info.canonical_name),
                (!info.kind.is_encoding_value()).then_some(info.kind)
            );
            assert_eq!(info.kind.canonical_name(), info.canonical_name);
            assert_eq!(info.marker, info.kind.marker());
            assert_eq!(info.close_method, info.kind.close_method());
            assert_eq!(info.handle_family, info.kind.handle_family());
            assert_eq!(info.arity, info.kind.arity());
            assert_eq!(info.roles, info.kind.roles());
        }
    }

    #[test]
    fn lookup_rejects_user_names() {
        assert_eq!(lookup_builtin_type("UserOption"), None);
        assert_eq!(lookup_builtin_type("user.Option"), None);
        assert_eq!(lookup_builtin_type("user.MonitorRef"), None);
    }

    #[test]
    fn lookup_accepts_exact_renamed_monitor_carriers() {
        assert_eq!(
            lookup_builtin_type("link_monitor.MonitorRef"),
            Some(BuiltinType::MonitorRef)
        );
        assert_eq!(
            lookup_builtin_type("std.link_monitor.MonitorRef"),
            Some(BuiltinType::MonitorRef)
        );
    }

    #[test]
    fn lookup_accepts_exact_generated_enum_owners_without_foreign_leaf_fallback() {
        for fact in crate::builtin_enums::monomorphic_builtin_enums() {
            assert_eq!(
                lookup_builtin_type(fact.canonical_name),
                lookup_builtin_type(fact.name),
                "generated owner identity for {} must preserve its discriminator",
                fact.name
            );
            assert_eq!(
                lookup_builtin_type(&format!("foreign.{}", fact.name)),
                None,
                "a same-leaf foreign owner must not acquire the generated discriminator"
            );
        }
    }

    #[test]
    fn source_lifecycle_identity_requires_exact_owner_and_discriminator() {
        for (name, builtin) in [
            ("std.failure.CrashInfo", BuiltinType::CrashInfo),
            ("std.failure.CrashAction", BuiltinType::CrashAction),
        ] {
            assert!(has_exact_source_owned_lifecycle_identity(
                name,
                Some(builtin)
            ));
            assert!(!has_exact_source_owned_lifecycle_identity(name, None));
            assert!(!has_exact_source_owned_lifecycle_identity(
                name,
                Some(BuiltinType::SendError)
            ));
            assert!(!has_exact_source_owned_lifecycle_identity(
                crate::short_name(name),
                Some(builtin)
            ));
            assert!(!has_exact_source_owned_lifecycle_identity(
                &format!("foreign.{}", crate::short_name(name)),
                Some(builtin)
            ));
        }
    }

    #[test]
    fn lookup_accepts_exact_stream_owners_without_leaf_fallback() {
        assert_eq!(
            lookup_builtin_type("std.stream.Sink"),
            Some(BuiltinType::Sink)
        );
        assert_eq!(
            lookup_builtin_type("std.stream.Stream"),
            Some(BuiltinType::Stream)
        );
        assert_eq!(lookup_builtin_type("std.stream.stream.Sink"), None);
        assert_eq!(lookup_builtin_type("acme.stream.Stream"), None);
    }

    #[test]
    fn opaque_pointer_abi_facts_are_exact() {
        let expected = [
            BuiltinType::Vec,
            BuiltinType::HashMap,
            BuiltinType::HashSet,
            BuiltinType::Rc,
            BuiltinType::Weak,
            BuiltinType::Stream,
            BuiltinType::Sink,
            BuiltinType::ActorHandle,
            BuiltinType::ActorFn,
            BuiltinType::Generator,
        ];

        for info in builtin_types() {
            assert_eq!(
                info.kind.lowers_as_opaque_pointer_abi(),
                expected.contains(&info.kind),
                "{:?} opaque-pointer ABI classification",
                info.kind
            );
        }
    }

    #[test]
    fn builtin_type_serde_round_trip() {
        let json = serde_json::to_string(&BuiltinType::Option).unwrap();
        assert_eq!(
            serde_json::from_str::<BuiltinType>(&json).unwrap(),
            BuiltinType::Option
        );
    }

    #[test]
    #[allow(clippy::too_many_lines, reason = "single builtin fact table")]
    fn handle_and_project_cap_facts_are_registered() {
        let expected = [
            (
                BuiltinType::ActorHandle,
                BuiltinTypeMarker::Resource,
                None,
                Some(BuiltinHandleFamily::ActorPid),
                0,
                &[
                    BuiltinTypeRole::ActorDispatchLocal,
                    BuiltinTypeRole::SupervisorHandle,
                ][..],
            ),
            (
                BuiltinType::ActorFn,
                BuiltinTypeMarker::Resource,
                Some("close"),
                Some(BuiltinHandleFamily::ActorPid),
                2,
                &[BuiltinTypeRole::ActorDispatchLocal][..],
            ),
            (
                BuiltinType::HewActor,
                BuiltinTypeMarker::Resource,
                Some("close"),
                Some(BuiltinHandleFamily::ActorRuntime),
                0,
                &[BuiltinTypeRole::WasmNativeOnlyHandle][..],
            ),
            (
                BuiltinType::BoxedActor,
                BuiltinTypeMarker::Resource,
                Some("close"),
                Some(BuiltinHandleFamily::ActorRuntime),
                0,
                &[BuiltinTypeRole::WasmNativeOnlyHandle][..],
            ),
            (
                BuiltinType::ActorState,
                BuiltinTypeMarker::Linear,
                None,
                Some(BuiltinHandleFamily::ActorState),
                1,
                &[BuiltinTypeRole::ActorStatePayload][..],
            ),
            (
                BuiltinType::MachineState,
                BuiltinTypeMarker::Linear,
                None,
                Some(BuiltinHandleFamily::MachineState),
                1,
                &[BuiltinTypeRole::MachineStatePayload][..],
            ),
        ];

        for (kind, marker, close_method, family, arity, roles) in expected {
            let info = builtin_types()
                .iter()
                .find(|info| info.kind == kind)
                .unwrap_or_else(|| panic!("missing builtin registration for {kind:?}"));
            assert_eq!(info.marker, marker, "{kind:?} marker");
            assert_eq!(info.close_method, close_method, "{kind:?} close method");
            assert_eq!(info.handle_family, family, "{kind:?} handle family");
            assert_eq!(info.arity, arity, "{kind:?} arity");
            assert_eq!(info.roles, roles, "{kind:?} roles");
        }
    }
}
