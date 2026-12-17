//! `RuntimeCallFamily` definition, capability/extern tables, and its checker-facing constructors.

#![allow(
    clippy::wildcard_imports,
    reason = "sibling split of one module; shares its item set"
)]

use super::value_kinds::*;
use super::{declared, ArrayValueOp, AsyncIoOp, FileReadOp, SupervisorPoolOp, TcpOp};
use crate::ResolvedTy;
use serde::{Deserialize, Serialize};
use strum::EnumIter;

/// Closed-set discriminator for every compiler-known runtime / builtin
/// call. One variant per `(method, generic-arity)` tuple. Adding a new
/// runtime operation means adding a variant here and classifying its emitter
/// route. Symbol-derived operations round-trip through `from_c_symbol`;
/// print operations also require their selected type and newline flag.
///
/// Variants are grouped by surface family; ordering within a group is
/// alphabetical by C-symbol leaf to ease diffing against the allowlist.
///
/// `non_exhaustive` is INTENTIONALLY OMITTED — this enum's whole purpose
/// is fail-closed exhaustiveness across consumer match sites (LESSONS P0
/// `match-fail-closed`). A future contributor cannot silently extend it
/// behind a wildcard arm; every consumer must add the new arm at the
/// next slice.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, EnumIter, Serialize, Deserialize)]
#[cfg_attr(feature = "sandbox-schema", derive(schemars::JsonSchema, ts_rs::TS))]
pub enum RuntimeCallFamily {
    AsyncIo(AsyncIoOp),
    Semaphore(super::SemaphoreOp),
    FileRead(FileReadOp),
    Service(super::ServiceOp),
    Tcp(TcpOp),
    /// Semantic operations over a distinct, owning encoding value.
    Encoding {
        format: EncodingFormat,
        op: EncodingOp,
    },
    // --- Actor cooperate/link/monitor/unlink/spawn surface ------------------
    /// `MonitorRef::close` → `hew_actor_demonitor(ref_id: u64) -> void`.
    /// In the drop path, codegen extracts `ref_id` from the struct alloca
    /// via `build_struct_gep` + `build_load` and passes it directly.
    /// Present as a `RuntimeCallFamily` variant for allowlist parity only;
    /// the canonical path is `RuntimeDropDescriptor::MonitorRefClose`.
    ActorDemonitor,
    ActorLink,
    ActorMonitor,
    ActorCaller,
    ActorRefusalLog,
    ActorUnlink,

    // --- Auto-injected mutex substrate (closure-env / generator-state) ------
    AutoMutexAlloc,
    AutoMutexFree,
    AutoMutexLock,
    AutoMutexUnlock,

    // --- Deque resource operations ------------------------------------------
    DequePopFront,
    DequePopBack,

    // --- Bytes value collection ops -----------------------------------------
    BytesAppend,
    BytesClear,
    /// `a + b` over `bytes`: a fresh buffer holding both inputs.
    BytesConcat,
    BytesContains,
    BytesDecodeUtf8,
    BytesDecodeUtf8Lossy,
    BytesEndsWith,
    BytesGet,
    BytesIndex,
    BytesIsEmpty,
    BytesLen,
    BytesPop,
    BytesPush,
    BytesSet,
    BytesSlice,
    /// `b[a..]` - the open-ended byte slice. The end bound is the receiver's
    /// own length, so the receiver expression is evaluated once.
    BytesSliceFrom,
    BytesStartsWith,
    /// `bytes::new` constructor callee identity. Codegen materialises the
    /// runtime `hew_bytes_new` call from the destination type.
    BytesNew,

    // --- CancellationToken retain/release/poll ------------------------------
    CancelTokenIsRequested,
    CancelTokenRelease,
    CancelTokenRetain,

    // --- Actor execution-context readers ------------------------------------
    ContextActorId,
    ContextSupervisor,
    ContextTraceSpan,

    ActorRequestRelease,
    ActorCallFree,
    ActorRequestTake,

    // --- Duration accessors (monomorphic time canaries) ---------------------
    DurationAbs,
    DurationHours,
    DurationIsZero,
    DurationMicros,
    DurationMillis,
    DurationMins,
    DurationNanos,
    DurationSecs,

    // --- Trait-object heap-box storage --------------------------------------
    DynBoxAlloc,
    DynBoxFree,

    // --- Layout-backed HashMap ---------------------------------------------
    HashMapContainsKeyLayout,
    HashMapClearLayout,
    HashMapCloneLayout,
    HashMapEntriesLayout,
    HashMapFreeLayout,
    HashMapGetLayout,
    HashMapInsertLayout,
    /// `m.keys()` / `m.values()` projection ops. Pre-staged: they ride
    /// the `Terminator::Call` route (checker `MethodTarget.symbol_name`),
    /// not `Instr::CallRuntimeAbi`, so their symbols are not in
    /// `known_runtime_symbols`. Catalogued so the codegen
    /// layout-fact walker classifies them by family, not symbol prefix.
    HashMapKeysLayout,
    HashMapLenLayout,
    /// The `HashMap::new` constructor surface form. A distinct callee
    /// identity from [`Self::HashMapNewWithLayout`]: the catalog row
    /// `"HashMap::new"` (`BuiltinLinkage::CalleeNameDispatchOnly`)
    /// survives to codegen as the literal callee name when the checker
    /// did not rewrite the construction to the synthesized
    /// `hew_hashmap_new_with_layout` form. Both identities are real at
    /// the `Terminator::Call` intercept; the bijection demands one
    /// variant per callee identity.
    HashMapNew,
    HashMapNewWithLayout,
    HashMapRemoveLayout,
    HashMapValuesLayout,

    // --- Layout-backed HashSet ---------------------------------------------
    HashSetContainsLayout,
    HashSetClearLayout,
    HashSetCloneLayout,
    HashSetFreeLayout,
    HashSetInsertLayout,
    HashSetIsEmptyLayout,
    HashSetLenLayout,
    /// The `HashSet::new` constructor surface form; see
    /// [`Self::HashMapNew`] for the two-identity rationale.
    HashSetNew,
    HashSetNewWithLayout,
    HashSetRemoveLayout,
    HashSetToVecLayout,

    // --- Instant accessors --------------------------------------------------
    InstantDurationSince,
    InstantElapsed,
    InstantNow,
    TimestampNow,

    // --- Math intrinsics ---------------------------------------------------
    // User-visible callee identities carried on MIR `Terminator::Call`; not
    // runtime C-ABI symbols and therefore absent from `known_runtime_symbols`.
    MathIntrinsic(MathIntrinsic),
    // Integer bit-manipulation methods (`x.count_ones()`, …). Same shape as
    // `MathIntrinsic`: a user-visible callee identity carried on MIR
    // `Terminator::Call`, not a runtime C-ABI symbol.
    IntMethod(IntBitOp, IntMethodWidth),
    // Non-trapping integer arithmetic (`x.wrapping_add(y)`, `x.saturating_sub(y)`).
    // Same shape as `IntMethod`.
    IntArith(IntArithKind, IntMethodWidth),
    // `f64` bit/classification methods (`x.to_bits()`, `x.is_nan()`, …).
    // Same shape as `IntMethod`.
    FloatMethod(FloatMethodOp),

    // --- Node operations ---------------------------------------------------
    // The `Node::*` variants are pre-staged Terminator::Call callee identities.
    // Their runtime FFI symbols are carried separately by the stdlib catalog;
    // the family records the source-level builtin identity used by checker,
    // MIR, and codegen dispatch.
    NodeConnect,
    NodeId,
    /// The identity and location accessors `std/builtins.hew` declares through
    /// `#[extern_symbol]`. Each borrows its receiver: a `NodeId` or `Location`
    /// is a by-value identity snapshot whose drop frees nothing. Accessors
    /// return either a fresh owned string or a bit-copied field.
    NodeIdDisplay,
    LocationNodeId,
    LocationIncarnation,
    LocationDisplay,
    NodeIdentityKey,
    NodeLookup,
    NodeRegister,
    NodeUnregister,
    NodeWhereis,
    NodeShutdown,
    NodeStart,

    // --- User metrics (#1862) -----------------------------------------------
    // `std::metrics` emit path: register-or-get + mutate developer-defined
    // counters/gauges/histograms (and their labelled `*Vec` forms). Non-
    // suspending, non-consuming (handles are Copy index IDs).
    MetricCounterRegister,
    MetricCounterInc,
    MetricCounterAdd,
    MetricGaugeRegister,
    MetricGaugeSet,
    MetricGaugeInc,
    MetricGaugeDec,
    MetricGaugeAdd,
    MetricHistogramRegister,
    /// Bucketless histogram register (name-only ABI). The bucketed
    /// `MetricHistogramRegister` takes a raw `(*const i64, len)` array that a
    /// Hew `extern "C"` declaration cannot express, so the stdlib reaches this
    /// scalar entry point instead; it registers a histogram with no buckets
    /// (just the running observation count).
    MetricHistogramRegisterSimple,
    MetricHistogramRecord,
    MetricVecRegister,
    MetricVecWith,

    // --- Observe ------------------------------------------------------------
    ObserveReadU64,
    ObserveScrape,
    ObserveSeries,
    ObserveBarrier,

    // --- Rc/Weak ownership --------------------------------------------------
    RcClone,
    RcDowngrade,
    RcDrop,
    RcGet,
    RcIsUnique,
    RcNew,
    RcSet,
    RcStrongCount,
    RcWeakCount,
    WeakCloneRc,
    WeakDropRc,
    WeakUpgradeRc,

    // --- Regex runtime ABI --------------------------------------------------
    RegexCapture,
    RegexCaptureSpans,
    RegexGroupPresent,
    RegexGroupText,
    RegexCompile,
    RegexFreeCapture,
    /// Value-position regex literal materialisation (`let pat = re"..."`).
    /// Operand zero is the literal's slot index; the result is the handle SIR
    /// wraps in a `std.text.regex.Pattern`, exactly as `regex.new` wraps the
    /// handle `hew_regex_new` returns. Codegen GEP-loads the compiled
    /// `*HewRegex` from `@hew_regex_handles[literal_id]` (the same load
    /// `RegexMatch` performs) and clones it, because that pattern's scope exit
    /// frees its handle and the module slot outlives every value built from it.
    /// The C-symbol spelling `hew_regex_handle` names the synthetic family for
    /// the round-trip bijection only; the call it emits is `hew_regex_clone`.
    RegexHandle,
    RegexMatch,

    // --- Reply channel surface (select{} actor-ask arm) ---------------------
    ReplyChannelCancel,
    ReplyChannelFree,
    ReplyChannelNew,
    /// Waiter-side payload free — frees the libc-allocated reply
    /// buffer that the runtime publishes back to the ask call site.
    /// Distinct from `LambdaBodyAllocReplyBuf` (body-side allocator)
    /// and from `ReplyChannelFree` (handle-level cleanup).
    ReplyPayloadFree,
    ReplyWait,

    // --- Select winner-picker ----------------------------------------------
    SelectFirst,

    // --- Sink<T> -----------------------------------------------------------
    // `send` rides the element-layout-witness `StreamSendLayout` entry (see
    // the Stream note below); `try_send` is its non-parking peer.
    SinkClone,
    SinkClose,

    // --- Stream<T> ---------------------------------------------------------
    // recv/try_recv/send/try_send ride the element-layout-witness `*_layout`
    // entries (one symbol per operation for every describable element type;
    // the element identity travels on the checker-resolved `Option<T>` /
    // value type, never on the symbol). They are pre-staged: codegen
    // intercepts the `Terminator::Call` by callee identity, so they are not
    // in `known_runtime_symbols`. `consumes_receiver()` is
    // `true` for `StreamClose`/`SinkClose` to mirror
    // `runtime_symbol_consumes_receiver`.
    StreamClose,
    StreamPipe,
    StreamFromGenerator,
    SinkFromEncoder,
    StreamNextLayout,
    /// The two halves of one `stream.pipe` allocation, extracted by the
    /// source intrinsics `std.stream.pair_sink` / `pair_stream`.
    StreamPairSink,
    StreamPairStream,
    WatchStateReader,
    StreamSendLayout,
    StreamTake,
    StreamTryNextLayout,
    StreamTrySendLayout,

    CharIsDigit,
    CharIsLetter,
    CharIsAlphanumeric,
    CharIsWhitespace,
    CharIsUpper,
    CharIsLower,
    CharIsPunctuation,
    CharIsControl,
    CharIsAscii,
    CharToUpper,
    CharToLower,
    CharToTitle,
    CharLenUtf8,
    CharToDigit,
    CharFromI64,
    CharFromU64,

    // --- String runtime helpers --------------------------------------------
    StringGet,
    StringGetRange,
    StringSliceRange,
    StringAppend,
    StringPush,
    StringClear,
    /// Interpolation segments rendered straight onto the owned accumulator.
    StringAppendI64,
    StringAppendU64,
    StringAppendF64,
    StringAppendBool,
    /// A literal segment, passed as static bytes and a length.
    StringAppendLiteral,
    StringFindFrom,
    StringByteLen,
    StringConcat,
    StringEquals,
    StringCompare,
    StringStartsWith,
    StringEndsWith,
    StringContains,
    StringIsEmpty,
    StructuralFormat,
    StringFind,
    StringIndex,
    StringCursorStep,
    StringLen,
    /// `s.repeat(n)` - a fresh string of `n` concatenated copies.
    StringRepeat,
    StringReplace,
    StringClone,
    /// `s.split(sep)` - a fresh `Vec<string>` of the separated parts.
    StringSplit,
    /// `s.lines()` - a fresh `Vec<string>` split on line boundaries.
    StringLines,
    StringSliceCodepoints,
    StringSliceCodepointsFrom,
    StringToLowercase,
    StringToBytes,
    StringToUppercase,
    StringTrim,
    U8ToString,
    I32ToString,
    I64ToString,
    U32ToString,
    U64ToString,
    F64ToString,
    CharToString,
    /// The selected type and newline choice are required in addition to the
    /// shared C symbol; they cannot be reconstructed from that symbol alone.
    Print {
        kind: PrintKind,
        newline: bool,
    },
    /// Flush the standard streams and terminate the process with a Hew exit
    /// code. The call never returns.
    ProcessExit,
    /// Request an orderly program stop and return at once. The flags record
    /// which labelled arguments the call wrote; the operands are the written
    /// ones in `within`, `code` order. Each backend encodes an omitted one
    /// itself: native passes `within_ns < 0` for no deadline and
    /// `has_code = false` to keep the status `main` or a fault determines.
    ProcessShutdown {
        within: bool,
        code: bool,
    },
    /// Queue one borrowed diagnostic string on standard error.
    StderrWrite,
    BoolToString,

    // --- Supervisor --------------------------------------------------------
    /// Capture the stable direct identity for a live supervisor binding.
    SupervisorDirectId,
    SupervisorChildGet,
    /// Resolve a static child role through a stable supervisor identity and
    /// return the current incarnation's opaque actor token.
    LocalPidSupervisorChildGet,
    SupervisorNestedGet,
    /// `hew_supervisor_pool_child_get(sup, pool_key, index) -> ChildLookupResult`
    /// — resolve a static-pool member through its live static slot. Emitted by
    /// the MIR static-pool accessor (`sup.pool[i]` / `.get(i)`).
    SupervisorPoolChildGet,
    /// Resolve a static-pool index to its stable static-child slot without
    /// consulting the member incarnation or liveness state.
    LocalPidSupervisorPoolChildRefGet,
    /// `hew_supervisor_pool_len(sup, pool_key) -> i64` — the static-pool member
    /// count (`sup.pool.len()`).
    SupervisorPoolLen,
    SupervisorStop,

    // --- Active transport attach (network actor binding) -------------------
    // Pre-staged method calls dispatch via callee-name intercepts that
    // synthesize concrete actor protocol IDs at codegen time.
    TlsAttachLocal,
    WebSocketAttachLocal,

    // --- Task ABI (scope{}/spawn/await) ------------------------------------
    TaskFree,
    GeneratorFree,

    // --- Vec<T> ------------------------------------------------------------
    /// Final semantic values; target lowering chooses layout-backed runtime entry points.
    Vector(VecValueOp),
    Array(ArrayValueOp),
    /// `sup.pool[i]`, `sup.pool.get(i)` and `await_restart sup.pool[i]`.
    SupervisorPool(SupervisorPoolOp),
    Map(MapValueOp),
    Set(SetValueOp),
    VecAppend,
    VecClear,
    VecClone,
    VecCloneLayout,
    VecCloneOwned,
    VecContainsLayout,
    VecContainsOwned,
    VecContainsScalar(VecContainsScalarElem),
    VecGet(VecGetElem),
    VecIsEmpty,
    VecJoinStr,
    VecLen,
    VecNew,
    VecPopBool,
    VecPopLayout,
    VecPopOwned,
    VecPushBool,
    VecPushLayout,
    VecPushOwned,
    VecPushOwnedMove,
    /// Closed scalar Vec ABI matrix (`hew_vec_{push,pop,set,remove_at}_$elem`).
    VecScalar {
        op: VecScalarOp,
        elem: VecScalarElem,
    },
    VecRemoveAtBool,
    VecRemoveAtLayout,
    VecRemoveAtOwned,
    VecSetBool,
    VecSetLayout,
    VecSetOwned,
    VecSetOwnedMove,
    VecSliceRange(VecSliceElem),

    // --- Trait-object dispatch diagnostics ---------------------------------
    VtableDispatchPanicOnOob,
}

/// Module-level runtime authorities implied by typed runtime-call families.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RuntimeCapability {
    Metrics,
    Node,
}

/// Checker-owned surface type shapes for canonical stdlib extern methods.
///
/// This is intentionally narrower than the runtime's physical C ABI.  It
/// describes the checked Hew declaration that may mint a typed
/// [`RuntimeCallFamily`], so a linker spelling plus matching arity is never
/// enough to select a special lowering path.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CanonicalExternTy {
    Bytes,
    Char,
    U8,
    I64,
    U64,
    Bool,
    String,
    Unit,
    OptionU8,
    OptionI64,
    OptionChar,
    VecString,
    VecChar,
    Duration,
    Instant,
    Timestamp,
}

impl CanonicalExternTy {
    const fn matches(self, ty: &crate::Ty) -> bool {
        match self {
            Self::Bytes => matches!(ty, crate::Ty::Bytes),
            Self::Char => matches!(ty, crate::Ty::Char),
            Self::U8 => matches!(ty, crate::Ty::U8),
            Self::I64 => matches!(ty, crate::Ty::I64),
            Self::U64 => matches!(ty, crate::Ty::U64),
            Self::Bool => matches!(ty, crate::Ty::Bool),
            Self::String => matches!(ty, crate::Ty::String),
            Self::Unit => matches!(ty, crate::Ty::Unit),
            Self::Duration => matches!(ty, crate::Ty::Duration),
            Self::Instant => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Instant), args, .. } if args.is_empty()
            ),
            Self::Timestamp => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Timestamp), args, .. } if args.is_empty()
            ),
            Self::VecString => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Vec), args, .. } if matches!(args.as_slice(), [crate::Ty::String])
            ),
            Self::VecChar => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Vec), args, .. } if matches!(args.as_slice(), [crate::Ty::Char])
            ),
            Self::OptionU8 => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Option), args, .. } if matches!(args.as_slice(), [crate::Ty::U8])
            ),
            Self::OptionI64 => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Option), args, .. } if matches!(args.as_slice(), [crate::Ty::I64])
            ),
            Self::OptionChar => matches!(
                ty,
                crate::Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Option), args, .. } if matches!(args.as_slice(), [crate::Ty::Char])
            ),
        }
    }
}

/// The expected signature of a shipped extern method. The checker binds
/// this contract to the declaration before checking callers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CanonicalStdlibExternSignature {
    pub receiver: CanonicalExternTy,
    pub has_receiver: bool,
    pub name: &'static str,
    pub symbol: &'static str,
    pub family: RuntimeCallFamily,
    pub params: &'static [CanonicalExternTy],
    pub result: CanonicalExternTy,
}

impl CanonicalStdlibExternSignature {
    pub(crate) fn matches_signature(
        self,
        endpoint: &str,
        params: &[crate::CallableParameter<crate::Ty>],
        result: &crate::Ty,
    ) -> bool {
        endpoint == self.symbol
            && params.len() == self.params.len()
            && self.params.iter().zip(params).all(|(expected, actual)| {
                expected.matches(&actual.ty)
                    && actual.ownership == crate::ParameterOwnership::Borrow
            })
            && self.result.matches(result)
    }
}

// The checked method signature omits its receiver.
const EMPTY: &[CanonicalExternTy] = &[];
const U8: &[CanonicalExternTy] = &[CanonicalExternTy::U8];
const I64: &[CanonicalExternTy] = &[CanonicalExternTy::I64];
const I64_U8: &[CanonicalExternTy] = &[CanonicalExternTy::I64, CanonicalExternTy::U8];
const BYTES: &[CanonicalExternTy] = &[CanonicalExternTy::Bytes];
const STRING: &[CanonicalExternTy] = &[CanonicalExternTy::String];

/// Extern bridges awaiting migration to declaration-generated contracts.
/// Admission still requires exact source signatures and trusted modules.
const HANDWRITTEN_STD_IO_EXTERN_SIGNATURES: &[CanonicalStdlibExternSignature] = &[
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_digit",
        symbol: "hew_char_is_digit",
        family: RuntimeCallFamily::CharIsDigit,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_letter",
        symbol: "hew_char_is_letter",
        family: RuntimeCallFamily::CharIsLetter,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_alphanumeric",
        symbol: "hew_char_is_alphanumeric",
        family: RuntimeCallFamily::CharIsAlphanumeric,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_whitespace",
        symbol: "hew_char_is_whitespace",
        family: RuntimeCallFamily::CharIsWhitespace,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_upper",
        symbol: "hew_char_is_upper",
        family: RuntimeCallFamily::CharIsUpper,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_lower",
        symbol: "hew_char_is_lower",
        family: RuntimeCallFamily::CharIsLower,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_punctuation",
        symbol: "hew_char_is_punctuation",
        family: RuntimeCallFamily::CharIsPunctuation,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_control",
        symbol: "hew_char_is_control",
        family: RuntimeCallFamily::CharIsControl,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "is_ascii",
        symbol: "hew_char_is_ascii",
        family: RuntimeCallFamily::CharIsAscii,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "to_upper",
        symbol: "hew_char_to_upper",
        family: RuntimeCallFamily::CharToUpper,
        params: EMPTY,
        result: CanonicalExternTy::Char,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "to_lower",
        symbol: "hew_char_to_lower",
        family: RuntimeCallFamily::CharToLower,
        params: EMPTY,
        result: CanonicalExternTy::Char,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "to_title",
        symbol: "hew_char_to_title",
        family: RuntimeCallFamily::CharToTitle,
        params: EMPTY,
        result: CanonicalExternTy::Char,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "len_utf8",
        symbol: "hew_char_len_utf8",
        family: RuntimeCallFamily::CharLenUtf8,
        params: EMPTY,
        result: CanonicalExternTy::I64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Char,
        has_receiver: true,
        name: "to_digit",
        symbol: "hew_char_to_digit",
        family: RuntimeCallFamily::CharToDigit,
        params: I64,
        result: CanonicalExternTy::OptionI64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::I64,
        has_receiver: true,
        name: "try_to_char",
        symbol: "hew_char_from_i64",
        family: RuntimeCallFamily::CharFromI64,
        params: EMPTY,
        result: CanonicalExternTy::OptionChar,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::U64,
        has_receiver: true,
        name: "try_to_char",
        symbol: "hew_char_from_u64",
        family: RuntimeCallFamily::CharFromU64,
        params: EMPTY,
        result: CanonicalExternTy::OptionChar,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "append",
        symbol: "hew_bytes_append",
        family: RuntimeCallFamily::BytesAppend,
        params: BYTES,
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "clear",
        symbol: "hew_bytes_clear",
        family: RuntimeCallFamily::BytesClear,
        params: EMPTY,
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "get",
        symbol: "hew_bytes_get",
        family: RuntimeCallFamily::BytesGet,
        params: I64,
        result: CanonicalExternTy::OptionU8,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "pop",
        symbol: "hew_bytes_pop",
        family: RuntimeCallFamily::BytesPop,
        params: EMPTY,
        result: CanonicalExternTy::OptionU8,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "push",
        symbol: "hew_bytes_push",
        family: RuntimeCallFamily::BytesPush,
        params: U8,
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::Bytes,
        has_receiver: true,
        name: "set",
        symbol: "hew_bytes_set",
        family: RuntimeCallFamily::BytesSet,
        params: I64_U8,
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "byte_len",
        symbol: "hew_string_byte_length",
        family: RuntimeCallFamily::StringByteLen,
        params: EMPTY,
        result: CanonicalExternTy::I64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "contains",
        symbol: "hew_string_contains",
        family: RuntimeCallFamily::StringContains,
        params: STRING,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "starts_with",
        symbol: "hew_string_starts_with",
        family: RuntimeCallFamily::StringStartsWith,
        params: STRING,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "ends_with",
        symbol: "hew_string_ends_with",
        family: RuntimeCallFamily::StringEndsWith,
        params: STRING,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "is_empty",
        symbol: "hew_string_is_empty",
        family: RuntimeCallFamily::StringIsEmpty,
        params: EMPTY,
        result: CanonicalExternTy::Bool,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "find",
        symbol: "hew_string_find",
        family: RuntimeCallFamily::StringFind,
        params: STRING,
        result: CanonicalExternTy::OptionI64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "push",
        symbol: "hew_string_push",
        family: RuntimeCallFamily::StringPush,
        params: &[CanonicalExternTy::Char],
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "clear",
        symbol: "hew_string_clear",
        family: RuntimeCallFamily::StringClear,
        params: EMPTY,
        result: CanonicalExternTy::Unit,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "find_from",
        symbol: "hew_string_find_from",
        family: RuntimeCallFamily::StringFindFrom,
        params: &[CanonicalExternTy::String, CanonicalExternTy::I64],
        result: CanonicalExternTy::OptionI64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "get",
        symbol: "hew_string_get",
        family: RuntimeCallFamily::StringGet,
        params: I64,
        result: CanonicalExternTy::OptionChar,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "len",
        symbol: "hew_string_length",
        family: RuntimeCallFamily::StringLen,
        params: EMPTY,
        result: CanonicalExternTy::I64,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "to_bytes",
        symbol: "hew_string_to_bytes",
        family: RuntimeCallFamily::StringToBytes,
        params: EMPTY,
        result: CanonicalExternTy::Bytes,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "to_upper",
        symbol: "hew_string_to_uppercase",
        family: RuntimeCallFamily::StringToUppercase,
        params: EMPTY,
        result: CanonicalExternTy::String,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "to_lower",
        symbol: "hew_string_to_lowercase",
        family: RuntimeCallFamily::StringToLowercase,
        params: EMPTY,
        result: CanonicalExternTy::String,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "repeat",
        symbol: "hew_string_repeat",
        family: RuntimeCallFamily::StringRepeat,
        params: &[CanonicalExternTy::I64],
        result: CanonicalExternTy::String,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "split",
        symbol: "hew_string_split",
        family: RuntimeCallFamily::StringSplit,
        params: &[CanonicalExternTy::String],
        result: CanonicalExternTy::VecString,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "lines",
        symbol: "hew_string_lines",
        family: RuntimeCallFamily::StringLines,
        params: EMPTY,
        result: CanonicalExternTy::VecString,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "replace",
        symbol: "hew_string_replace",
        family: RuntimeCallFamily::StringReplace,
        params: &[CanonicalExternTy::String, CanonicalExternTy::String],
        result: CanonicalExternTy::String,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "clone",
        symbol: "hew_string_clone",
        family: RuntimeCallFamily::StringClone,
        params: EMPTY,
        result: CanonicalExternTy::String,
    },
    CanonicalStdlibExternSignature {
        receiver: CanonicalExternTy::String,
        has_receiver: true,
        name: "trim",
        symbol: "hew_string_trim",
        family: RuntimeCallFamily::StringTrim,
        params: EMPTY,
        result: CanonicalExternTy::String,
    },
];

static CANONICAL_STD_IO_EXTERN_SIGNATURES: std::sync::LazyLock<
    Vec<CanonicalStdlibExternSignature>,
> = std::sync::LazyLock::new(|| {
    let mut entries = HANDWRITTEN_STD_IO_EXTERN_SIGNATURES.to_vec();
    entries.extend(
        declared::DECLARED_DIRECT_RUNTIME_METHODS
            .iter()
            .map(|method| method.signature),
    );
    entries
});

/// Find the contract to bind to an inherent method during registration.
#[must_use]
pub(crate) fn std_extern_method_contract(
    receiver: &crate::Ty,
    name: &str,
) -> Option<&'static CanonicalStdlibExternSignature> {
    canonical_std_io_extern_signatures()
        .iter()
        .find(|entry| entry.name == name && entry.receiver.matches(receiver))
}

#[must_use]
pub fn canonical_std_io_extern_signatures() -> &'static [CanonicalStdlibExternSignature] {
    &CANONICAL_STD_IO_EXTERN_SIGNATURES
}

impl RuntimeCallFamily {
    /// The catalogue identity of `shutdown`. Each call site selects the
    /// shape its written labels give.
    pub const SHUTDOWN: Self = Self::ProcessShutdown {
        within: false,
        code: false,
    };

    /// Selected value operations invoked by this collection kernel. Their
    /// concrete bodies contribute faults and suspension to the caller.
    #[must_use]
    pub const fn value_callback_capabilities(self) -> &'static [crate::ValueCapability] {
        use crate::ValueCapability::{Eq, Hash};
        match self {
            Self::Map(
                MapValueOp::Index
                | MapValueOp::Get
                | MapValueOp::GetBorrow
                | MapValueOp::ContainsKey
                | MapValueOp::Insert
                | MapValueOp::InsertVacant
                | MapValueOp::Remove,
            )
            | Self::Set(SetValueOp::Contains | SetValueOp::Insert | SetValueOp::Remove) => {
                &[Hash, Eq]
            }
            Self::Vector(VecValueOp::Contains) => &[Eq],
            _ => &[],
        }
    }

    #[must_use]
    pub const fn encoding_format(self) -> Option<EncodingFormat> {
        match self {
            Self::Encoding { format, .. } => Some(format),
            _ => None,
        }
    }

    /// Families backed by checked, monomorphic std extern declarations.
    pub(crate) const fn is_std_extern_family(self) -> bool {
        matches!(
            self,
            Self::Encoding { .. }
                | Self::DequePopFront
                | Self::DequePopBack
                | Self::FileRead(_)
                | Self::StreamClose
                | Self::Tcp(_)
                | Self::Semaphore(_)
                | Self::AsyncIo(_)
        )
    }

    /// Compare the runtime family against the ABI of its checked declaration.
    /// Encoding mutations return an updated owner in SIR and use a borrowed
    /// receiver and void result at the source extern boundary.
    #[must_use]
    pub(crate) fn matches_source_extern_signature(
        self,
        defs: &crate::DefTable,
        params: &[ResolvedTy],
        result: &ResolvedTy,
        consuming: &[bool],
    ) -> bool {
        let Some(contract) = self.semantic_contract() else {
            return false;
        };
        let updates_receiver = matches!(
            (self, contract.result),
            (
                Self::Encoding { .. },
                RuntimeResultEffect::UpdatedReceiver(_)
            )
        );
        if consuming.len() != contract.arguments.len()
            || !consuming.iter().zip(contract.arguments).enumerate().all(
                |(index, (actual, argument))| {
                    *actual
                        == (argument.effect == RuntimeArgumentEffect::Move
                            && !(updates_receiver && index == 0))
                },
            )
        {
            return false;
        }
        let result = if let Self::Semaphore(operation) = self {
            let Some(semantic_result) = operation.source_extern_result(result) else {
                return false;
            };
            semantic_result
        } else {
            result
        };
        if updates_receiver {
            *result == ResolvedTy::Unit
                && params
                    .first()
                    .is_some_and(|receiver| contract.matches_signature(defs, params, receiver))
        } else {
            contract.matches_signature(defs, params, result)
        }
    }

    /// Canonical checker signature for compiler-registered builtins whose
    /// source identity differs from their runtime ABI symbol.
    #[must_use]
    pub const fn checker_signature_key(self) -> Option<&'static str> {
        match self {
            Self::RcNew => Some("Rc::new"),
            _ => None,
        }
    }

    /// Resolve a checker-selected builtin signature to its typed identity.
    /// Dotted and namespaced syntax have already converged on this key.
    #[must_use]
    pub fn from_checker_signature(signature_key: &str) -> Option<Self> {
        if signature_key == Self::RcNew.checker_signature_key()? {
            return Some(Self::RcNew);
        }
        Self::from_c_symbol(signature_key)
    }

    /// Exact source declaration allowed to publish this floor operation.
    /// Import aliases retain this owner; a same-named function cannot claim it.
    #[must_use]
    pub fn source_intrinsic_declaration(self) -> Option<&'static str> {
        match self {
            Self::StreamPipe => Some("std.stream.pipe_halves"),
            Self::StreamPairSink => Some("std.stream.pair_sink"),
            Self::StreamPairStream => Some("std.stream.pair_stream"),
            Self::WatchStateReader => Some("std.machine.watch.state_reader"),
            Self::StreamFromGenerator => Some("std.stream.from_generator"),
            Self::SinkFromEncoder => Some("std.stream.from_encoder"),
            Self::BytesDecodeUtf8 => Some("std.encoding.utf8.decode"),
            Self::BytesDecodeUtf8Lossy => Some("std.encoding.utf8.decode_lossy"),
            _ => None,
        }
    }

    /// Generic parameters admitted by a source-owned floor operation.
    #[must_use]
    pub const fn source_intrinsic_type_params(self) -> &'static [&'static str] {
        match self {
            Self::StreamPipe
            | Self::StreamPairSink
            | Self::StreamPairStream
            | Self::WatchStateReader
            | Self::StreamFromGenerator
            | Self::SinkFromEncoder => &["T"],
            _ => &[],
        }
    }

    /// Resolve an exact compiler-owned stdlib catalogue endpoint to its
    /// runtime family. Catalogue endpoint identity is established before this
    /// call; arbitrary source names never reach it.
    #[must_use]
    #[allow(
        clippy::too_many_lines,
        reason = "one closed table maps every catalog endpoint to its family"
    )]
    pub fn from_catalog_endpoint(endpoint: &str) -> Option<Self> {
        match endpoint {
            "hew_node_id_display" => Some(Self::NodeIdDisplay),
            "hew_location_node_id" => Some(Self::LocationNodeId),
            "hew_location_incarnation" => Some(Self::LocationIncarnation),
            "hew_location_display" => Some(Self::LocationDisplay),
            "machine.watch.state_reader" => Some(Self::WatchStateReader),
            "stream.pipe" => Some(Self::StreamPipe),
            "stream.pair_sink" => Some(Self::StreamPairSink),
            "stream.pair_stream" => Some(Self::StreamPairStream),
            "stream.from_generator" => Some(Self::StreamFromGenerator),
            "stream.from_encoder" => Some(Self::SinkFromEncoder),
            "println_i32" => Some(Self::Print {
                kind: PrintKind::I32,
                newline: true,
            }),
            "println_i64" => Some(Self::Print {
                kind: PrintKind::I64,
                newline: true,
            }),
            "println_u8" => Some(Self::Print {
                kind: PrintKind::U8,
                newline: true,
            }),
            "println_u32" => Some(Self::Print {
                kind: PrintKind::U32,
                newline: true,
            }),
            "println_u64" => Some(Self::Print {
                kind: PrintKind::U64,
                newline: true,
            }),
            "println_f64" => Some(Self::Print {
                kind: PrintKind::F64,
                newline: true,
            }),
            "println_bool" => Some(Self::Print {
                kind: PrintKind::Bool,
                newline: true,
            }),
            "println_str" => Some(Self::Print {
                kind: PrintKind::Str,
                newline: true,
            }),
            "print_i32" => Some(Self::Print {
                kind: PrintKind::I32,
                newline: false,
            }),
            "print_i64" => Some(Self::Print {
                kind: PrintKind::I64,
                newline: false,
            }),
            "print_u8" => Some(Self::Print {
                kind: PrintKind::U8,
                newline: false,
            }),
            "print_u32" => Some(Self::Print {
                kind: PrintKind::U32,
                newline: false,
            }),
            "print_u64" => Some(Self::Print {
                kind: PrintKind::U64,
                newline: false,
            }),
            "print_f64" => Some(Self::Print {
                kind: PrintKind::F64,
                newline: false,
            }),
            "print_bool" => Some(Self::Print {
                kind: PrintKind::Bool,
                newline: false,
            }),
            "print_str" => Some(Self::Print {
                kind: PrintKind::Str,
                newline: false,
            }),
            "to_string_u8" => Some(Self::U8ToString),
            "to_string_i32" => Some(Self::I32ToString),
            "to_string_i64" => Some(Self::I64ToString),
            "to_string_u32" => Some(Self::U32ToString),
            "to_string_u64" => Some(Self::U64ToString),
            "to_string_f64" => Some(Self::F64ToString),
            "to_string_char" => Some(Self::CharToString),
            "to_string_bool" => Some(Self::BoolToString),
            "string_concat" => Some(Self::StringConcat),
            "bytes::new" => Some(Self::BytesNew),
            "exit" => Some(Self::ProcessExit),
            "shutdown" => Some(Self::SHUTDOWN),
            "utf8.decode" => Some(Self::BytesDecodeUtf8),
            "utf8.decode_lossy" => Some(Self::BytesDecodeUtf8Lossy),
            "Node::start" => Some(Self::NodeStart),
            "Node::connect" => Some(Self::NodeConnect),
            "Node::peer" => Some(Self::Service(super::ServiceOp::Peer)),
            "Node::register" => Some(Self::NodeRegister),
            "Node::unregister" => Some(Self::NodeUnregister),
            "whereis" => Some(Self::NodeWhereis),
            "Node::lookup" => Some(Self::NodeLookup),
            "Node::shutdown" => Some(Self::NodeShutdown),
            "Node::identity_key" => Some(Self::NodeIdentityKey),
            "Node::id" => Some(Self::NodeId),
            _ => None,
        }
    }

    /// Whether this runtime operation is demonstrably pure for `machine`
    /// transitions, guards, hooks, and transitive helpers.
    ///
    /// Derived from `self.row().authority == RuntimeAuthority::Value` plus an
    /// exhaustive classification of `RuntimeCallFamily` (no wildcard arm), so
    /// adding any new runtime operation forces its machine purity to be decided
    /// explicitly rather than drifting out of sync.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive per-variant machine purity classification with no wildcard fallback"
    )]
    pub const fn is_machine_pure(self) -> bool {
        if !matches!(self.row().authority, super::RuntimeAuthority::Value) {
            return false;
        }
        match self {
            // Pure value operations: local collection constructors, shared-handle
            // read/retain, arithmetic/math/char/string/bytes/duration/formatting
            // and immutable value accessors.
            Self::VecNew
            | Self::HashMapNew
            | Self::HashMapNewWithLayout
            | Self::HashSetNew
            | Self::HashSetNewWithLayout
            | Self::BytesNew
            | Self::RcNew
            | Self::RcClone
            | Self::RcGet
            | Self::MathIntrinsic(_)
            | Self::IntMethod(_, _)
            | Self::IntArith(_, _)
            | Self::FloatMethod(_)
            | Self::DurationAbs
            | Self::DurationHours
            | Self::DurationIsZero
            | Self::DurationMicros
            | Self::DurationMillis
            | Self::DurationMins
            | Self::DurationNanos
            | Self::DurationSecs
            | Self::InstantDurationSince
            | Self::CharIsDigit
            | Self::CharIsLetter
            | Self::CharIsAlphanumeric
            | Self::CharIsWhitespace
            | Self::CharIsUpper
            | Self::CharIsLower
            | Self::CharIsPunctuation
            | Self::CharIsControl
            | Self::CharIsAscii
            | Self::CharToUpper
            | Self::CharToLower
            | Self::CharToTitle
            | Self::CharLenUtf8
            | Self::CharToDigit
            | Self::CharFromI64
            | Self::CharFromU64
            | Self::StringGet
            | Self::StringGetRange
            | Self::StringSliceRange
            | Self::StringAppend
            | Self::StringPush
            | Self::StringClear
            | Self::StringAppendI64
            | Self::StringAppendU64
            | Self::StringAppendF64
            | Self::StringAppendBool
            | Self::StringAppendLiteral
            | Self::StringFindFrom
            | Self::StringByteLen
            | Self::StringConcat
            | Self::StringEquals
            | Self::StringCompare
            | Self::StringStartsWith
            | Self::StringEndsWith
            | Self::StringContains
            | Self::StringIsEmpty
            | Self::StructuralFormat
            | Self::StringFind
            | Self::StringIndex
            | Self::StringCursorStep
            | Self::StringLen
            | Self::StringRepeat
            | Self::StringReplace
            | Self::StringClone
            | Self::StringSplit
            | Self::StringLines
            | Self::StringSliceCodepoints
            | Self::StringSliceCodepointsFrom
            | Self::StringToLowercase
            | Self::StringToBytes
            | Self::StringToUppercase
            | Self::StringTrim
            | Self::U8ToString
            | Self::I32ToString
            | Self::I64ToString
            | Self::U32ToString
            | Self::U64ToString
            | Self::F64ToString
            | Self::CharToString
            | Self::BoolToString
            | Self::BytesAppend
            | Self::BytesClear
            | Self::BytesConcat
            | Self::BytesContains
            | Self::BytesDecodeUtf8
            | Self::BytesDecodeUtf8Lossy
            | Self::BytesEndsWith
            | Self::BytesGet
            | Self::BytesIndex
            | Self::BytesIsEmpty
            | Self::BytesLen
            | Self::BytesPop
            | Self::BytesPush
            | Self::BytesSet
            | Self::BytesSlice
            | Self::BytesSliceFrom
            | Self::BytesStartsWith
            | Self::NodeIdDisplay
            | Self::LocationNodeId
            | Self::LocationIncarnation
            | Self::LocationDisplay => true,

            // Shared mutability (`RcSet` writes through every sharer), refcount
            // inspection, opaque/internal runtime plumbing, collection ABI ops
            // (admitted separately via `CallTarget::RuntimeCollection`), and
            // Service/Ambient operations (also gated by `row().authority`).
            Self::AsyncIo(_)
            | Self::Semaphore(_)
            | Self::FileRead(_)
            | Self::Service(_)
            | Self::Tcp(_)
            | Self::Encoding { .. }
            | Self::ActorDemonitor
            | Self::ActorLink
            | Self::ActorMonitor
            | Self::ActorCaller
            | Self::ActorRefusalLog
            | Self::ActorUnlink
            | Self::AutoMutexAlloc
            | Self::AutoMutexFree
            | Self::AutoMutexLock
            | Self::AutoMutexUnlock
            | Self::DequePopFront
            | Self::DequePopBack
            | Self::CancelTokenIsRequested
            | Self::CancelTokenRelease
            | Self::CancelTokenRetain
            | Self::ContextActorId
            | Self::ContextSupervisor
            | Self::ContextTraceSpan
            | Self::ActorRequestRelease
            | Self::ActorCallFree
            | Self::ActorRequestTake
            | Self::DynBoxAlloc
            | Self::DynBoxFree
            | Self::HashMapContainsKeyLayout
            | Self::HashMapClearLayout
            | Self::HashMapCloneLayout
            | Self::HashMapEntriesLayout
            | Self::HashMapFreeLayout
            | Self::HashMapGetLayout
            | Self::HashMapInsertLayout
            | Self::HashMapKeysLayout
            | Self::HashMapLenLayout
            | Self::HashMapRemoveLayout
            | Self::HashMapValuesLayout
            | Self::HashSetContainsLayout
            | Self::HashSetClearLayout
            | Self::HashSetCloneLayout
            | Self::HashSetFreeLayout
            | Self::HashSetInsertLayout
            | Self::HashSetIsEmptyLayout
            | Self::HashSetLenLayout
            | Self::HashSetRemoveLayout
            | Self::HashSetToVecLayout
            | Self::InstantElapsed
            | Self::InstantNow
            | Self::TimestampNow
            | Self::NodeConnect
            | Self::NodeId
            | Self::NodeIdentityKey
            | Self::NodeLookup
            | Self::NodeRegister
            | Self::NodeUnregister
            | Self::NodeWhereis
            | Self::NodeShutdown
            | Self::NodeStart
            | Self::MetricCounterRegister
            | Self::MetricCounterInc
            | Self::MetricCounterAdd
            | Self::MetricGaugeRegister
            | Self::MetricGaugeSet
            | Self::MetricGaugeInc
            | Self::MetricGaugeDec
            | Self::MetricGaugeAdd
            | Self::MetricHistogramRegister
            | Self::MetricHistogramRegisterSimple
            | Self::MetricHistogramRecord
            | Self::MetricVecRegister
            | Self::MetricVecWith
            | Self::ObserveReadU64
            | Self::ObserveScrape
            | Self::ObserveSeries
            | Self::ObserveBarrier
            | Self::RcDowngrade
            | Self::RcDrop
            | Self::RcIsUnique
            | Self::RcSet
            | Self::RcStrongCount
            | Self::RcWeakCount
            | Self::WeakCloneRc
            | Self::WeakDropRc
            | Self::WeakUpgradeRc
            | Self::RegexCapture
            | Self::RegexCaptureSpans
            | Self::RegexGroupPresent
            | Self::RegexGroupText
            | Self::RegexCompile
            | Self::RegexFreeCapture
            | Self::RegexHandle
            | Self::RegexMatch
            | Self::ReplyChannelCancel
            | Self::ReplyChannelFree
            | Self::ReplyChannelNew
            | Self::ReplyPayloadFree
            | Self::ReplyWait
            | Self::SelectFirst
            | Self::SinkClone
            | Self::SinkClose
            | Self::StreamClose
            | Self::StreamPipe
            | Self::StreamFromGenerator
            | Self::SinkFromEncoder
            | Self::StreamNextLayout
            | Self::StreamPairSink
            | Self::StreamPairStream
            | Self::WatchStateReader
            | Self::StreamSendLayout
            | Self::StreamTake
            | Self::StreamTryNextLayout
            | Self::StreamTrySendLayout
            | Self::Print { .. }
            | Self::ProcessExit
            | Self::ProcessShutdown { .. }
            | Self::StderrWrite
            | Self::SupervisorDirectId
            | Self::SupervisorChildGet
            | Self::LocalPidSupervisorChildGet
            | Self::SupervisorNestedGet
            | Self::SupervisorPoolChildGet
            | Self::LocalPidSupervisorPoolChildRefGet
            | Self::SupervisorPoolLen
            | Self::SupervisorStop
            | Self::TlsAttachLocal
            | Self::WebSocketAttachLocal
            | Self::TaskFree
            | Self::GeneratorFree
            | Self::Vector(_)
            | Self::Array(_)
            | Self::SupervisorPool(_)
            | Self::Map(_)
            | Self::Set(_)
            | Self::VecAppend
            | Self::VecClear
            | Self::VecClone
            | Self::VecCloneLayout
            | Self::VecCloneOwned
            | Self::VecContainsLayout
            | Self::VecContainsOwned
            | Self::VecContainsScalar(_)
            | Self::VecGet(_)
            | Self::VecIsEmpty
            | Self::VecJoinStr
            | Self::VecLen
            | Self::VecPopBool
            | Self::VecPopLayout
            | Self::VecPopOwned
            | Self::VecPushBool
            | Self::VecPushLayout
            | Self::VecPushOwned
            | Self::VecPushOwnedMove
            | Self::VecScalar { .. }
            | Self::VecRemoveAtBool
            | Self::VecRemoveAtLayout
            | Self::VecRemoveAtOwned
            | Self::VecSetBool
            | Self::VecSetLayout
            | Self::VecSetOwned
            | Self::VecSetOwnedMove
            | Self::VecSliceRange(_)
            | Self::VtableDispatchPanicOnOob => false,
        }
    }
}
