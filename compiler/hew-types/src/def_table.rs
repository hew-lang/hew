//! Interned, provenance-invariant compile-time identity.
//!
//! The [`DefTable`] is the single minting authority for module and
//! declaration identity in a compile. It is owned by the checker, minted once
//! at `check_program` entry from the module graph, and published in
//! `TypeCheckOutput` so later pipeline stages consume identity instead of
//! re-deriving it from spellings.
//!
//! A dual-imported or root-vs-imported source resolves to one module identity,
//! and an exact source declaration resolves to one `DefId`. Downstream code
//! must carry these identities rather than reconstructing them from names.

use rustc_hash::FxHashMap as HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use crate::layered::{LayeredMap, Rows};
use crate::ReceiverInstance;
use hew_parser::ast::{Ident, Symbol, SyntaxContext};

/// Closed classification of source declarations and source-owned child bodies.
///
/// Together with [`DeclarationOccurrence`], this distinguishes declarations
/// which share an enclosing item span (actor and machine children). Adding a
/// new source declaration form therefore requires an explicit identity design
/// choice instead of silently falling back to a name-derived identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DeclarationKind {
    Const,
    Function,
    ExternFunction,
    Type,
    TypeAlias,
    Record,
    Trait,
    TraitMethod,
    ImplMethod,
    ImplBlock,
    Closure,
    CallableType,
    Actor,
    ActorInit,
    ActorReceive,
    ActorMethod,
    ActorRequestType,
    ActorResponseType,
    ActorStreamType,
    Supervisor,
    SupervisorBootstrap,
    SupervisorMethod,
    Machine,
    MachineEventType,
    MachineState,
    MachineEvent,
    MachineStateEntry,
    MachineStateExit,
    MachineTransition,
    /// An enum variant, a member of its enum.
    Variant,
    /// A trait default body materialized for one concrete receiver.
    DefaultImplMethod,
    /// The request record the checker synthesizes for a handler with no
    /// source declaration of its own (a lambda actor's `call`).
    RequestProtocol,
}

/// Exact source occurrence of a declaration.
///
/// `item_start..item_end` identifies the top-level parsed item in one source
/// module. `ordinal` is zero for the item itself and is the source-order index
/// among children of the same [`DeclarationKind`]. It is deliberately not a
/// display name: renamed import routes and aliases must converge.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct DeclarationOccurrence {
    module: Option<ModuleId>,
    item_start: usize,
    item_end: usize,
    item_discriminator: u32,
    kind: DeclarationKind,
    ordinal: u32,
}

impl DeclarationOccurrence {
    #[must_use]
    pub fn new(
        module: Option<ModuleId>,
        item_span: &std::ops::Range<usize>,
        kind: DeclarationKind,
        ordinal: usize,
    ) -> Self {
        Self::new_with_synthetic_ordinal(module, item_span, 0, kind, ordinal)
    }

    /// Construct an occurrence with an explicit discriminator for source-less
    /// AST inventories whose spans are synthetic (`0..0`). Real source spans
    /// deliberately ignore this value so route-dependent module assembly
    /// order can never split one physical declaration.
    ///
    /// # Panics
    ///
    /// Panics if either ordinal exceeds the compiler's `u32` occurrence
    /// representation.
    #[must_use]
    pub fn new_with_synthetic_ordinal(
        module: Option<ModuleId>,
        item_span: &std::ops::Range<usize>,
        synthetic_item_ordinal: usize,
        kind: DeclarationKind,
        ordinal: usize,
    ) -> Self {
        Self {
            module,
            item_start: item_span.start,
            item_end: item_span.end,
            item_discriminator: if item_span.is_empty() {
                u32::try_from(synthetic_item_ordinal)
                    .expect("more than u32::MAX synthetic source declarations in one module")
            } else {
                0
            },
            kind,
            ordinal: u32::try_from(ordinal)
                .expect("more than u32::MAX same-kind child declarations in one item"),
        }
    }

    /// A selection in an expanded module, before the checker interns its files.
    /// File-relative spans can coincide across peers. Keep the item index until
    /// the checker replaces it with the defining file's identity.
    ///
    /// # Panics
    /// Panics if the module has more than `u32::MAX` items.
    #[must_use]
    pub fn test_item(span: &std::ops::Range<usize>, index: usize) -> Self {
        Self {
            item_discriminator: u32::try_from(index).expect("too many module items"),
            ..Self::new(None, span, DeclarationKind::Function, 0)
        }
    }

    #[must_use]
    pub fn module(self) -> Option<ModuleId> {
        self.module
    }

    /// Attach the checker-interned source module to a frontend-selected
    /// occurrence. Discovery happens before the checker owns its module table,
    /// so root selections deliberately arrive with no module and are completed
    /// exactly once at the checker boundary.
    #[must_use]
    pub fn with_module(self, module: Option<ModuleId>) -> Self {
        Self { module, ..self }
    }

    #[must_use]
    pub fn kind(self) -> DeclarationKind {
        self.kind
    }

    /// Source-order index among declarations of this kind inside the item.
    #[must_use]
    pub fn ordinal(self) -> u32 {
        self.ordinal
    }

    /// The parsed item's source span, for diagnostics that point back at an
    /// already-established declaration.
    #[must_use]
    pub fn span(self) -> std::ops::Range<usize> {
        self.item_start..self.item_end
    }
}

/// Two distinct source declarations claimed one canonical path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclarationIdentityError {
    PathAlreadyDeclared {
        path: String,
        established_occurrence: DeclarationOccurrence,
        conflicting_occurrence: DeclarationOccurrence,
    },
    /// One declaration occurrence offered a second canonical spelling.
    SecondSpelling {
        established: String,
        conflicting: String,
    },
}

impl std::fmt::Display for DeclarationIdentityError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::PathAlreadyDeclared { path, .. } => {
                write!(
                    f,
                    "declaration path `{path}` was claimed by two source declarations"
                )
            }
            Self::SecondSpelling {
                established,
                conflicting,
            } => write!(
                f,
                "declaration `{established}` was offered a second spelling `{conflicting}`"
            ),
        }
    }
}

impl std::error::Error for DeclarationIdentityError {}

/// The declaration paths a lambda actor (`actor |msg| { .. }`) is minted under.
///
/// A lambda actor has no source name, so its identity is keyed by the exact
/// source span of its `actor` expression. Spans are file-relative, so a
/// lambda in a peer file of a directory module also names that file: two
/// peer files can hold lambdas at the same span. HIR synthesizes the actor
/// declaration these identities belong to.
#[must_use]
pub fn lambda_actor_declaration_path(
    module: Option<&str>,
    peer_file: Option<&str>,
    span: &std::ops::Range<usize>,
) -> String {
    let leaf = match peer_file {
        Some(file) => format!("#lambda@{file}_{}_{}", span.start, span.end),
        None => format!("#lambda@{}_{}", span.start, span.end),
    };
    module.map_or(leaf.clone(), |module| format!("{module}.{leaf}"))
}

/// The single receive handler of a lambda actor, under its actor's path.
#[must_use]
pub fn lambda_actor_handler_path(actor_path: &str) -> String {
    format!("{actor_path}::call")
}

/// Identity of one declared definition in the compilation's
/// [`DefTable`].
///
/// A `DefId` is meaningful only against the table that minted it. It carries
/// no spelling: diagnostics render it with [`DefTable::display`], linker
/// symbols with [`DefTable::path`].
///
/// # Compile-time boundary
///
/// A downstream layer cannot mint a definition identity, from a spelling or
/// from an index:
///
/// ```compile_fail
/// use hew_types::DefId;
///
/// let _identity = DefId::new("Widget");
/// ```
///
/// ```compile_fail
/// use hew_types::DefId;
///
/// let _identity = DefId(3);
/// ```
///
/// A spelling is not a key into an identity-keyed table:
///
/// ```compile_fail
/// use hew_types::DefId;
///
/// let table: rustc_hash::FxHashMap<DefId, ()> = rustc_hash::FxHashMap::new();
/// let _ = table.get("Widget");
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DefId(u32);

impl DefId {
    /// The first id, where a range over ordered ids starts.
    pub(crate) const FIRST: Self = Self(0);

    /// Library file and row within it. The compiler catalogue and
    /// program declarations have no library allocation.
    #[must_use]
    pub fn library_row(self) -> Option<(ModuleId, u32)> {
        let owner = self.library_owner()?;
        let offset = self.0 % SLOT_SIZE;
        (offset < MIRROR_START).then_some((owner, offset))
    }

    pub(crate) fn library_owner(self) -> Option<ModuleId> {
        (SLOT_SIZE..PROGRAM_START)
            .contains(&self.0)
            .then(|| ModuleId(self.0 / SLOT_SIZE - 1))
    }

    fn index(self) -> usize {
        self.0 as usize
    }

    /// The row index, for orderings that must not depend on anything but
    /// the table. Never a key: an index means nothing outside its table.
    pub(crate) fn index_u32(self) -> u32 {
        self.0
    }
}

/// Canonical identity of a declared nominal type.
///
/// A nominal is backed by the declaration identity, so two `Box` declarations
/// from different modules can never compare equal merely because they share a
/// leaf spelling.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct NominalId {
    declaration: DefId,
}

impl NominalId {
    #[must_use]
    pub(crate) fn from_minted_declaration(declaration: DefId) -> Self {
        Self { declaration }
    }

    /// The nominal identity of a declared type, actor or machine.
    #[must_use]
    pub fn of_declaration(declaration: DefId) -> Self {
        Self { declaration }
    }

    #[must_use]
    pub fn declaration(self) -> DefId {
        self.declaration
    }
}

/// Identity of one generic binder: the declaration that binds it and its
/// position in that declaration's parameter list.
///
/// A binder is never looked up by its spelling: `fn g<T>(x: T)` and a nominal
/// `type T` in the same module are distinct identities, so a parameter cannot
/// resolve to a nominal of the same name.
/// What owns a generic type parameter binder: a source declaration row or a
/// compiler builtin type catalogue.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ParamOwner {
    Declaration(DefId),
    Builtin(crate::BuiltinType),
}

impl ParamOwner {
    /// The source declaration owning this binder, when a source declaration binds it.
    #[must_use]
    pub const fn declaration(self) -> Option<DefId> {
        match self {
            Self::Declaration(id) => Some(id),
            Self::Builtin(_) => None,
        }
    }
}

impl From<DefId> for ParamOwner {
    fn from(owner: DefId) -> Self {
        Self::Declaration(owner)
    }
}

/// The identity of a generic type parameter binder: the declaration (or builtin
/// type catalogue) that introduces it and its 0-based position in that item's
/// parameter list.
///
/// A binder is never looked up by its spelling: `fn g<T>(x: T)` and a nominal
/// `type T` in the same module are distinct identities, so a parameter cannot
/// resolve to a nominal of the same name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TypeParamId {
    pub owner: ParamOwner,
    pub index: u16,
}

impl TypeParamId {
    /// The `index`-th parameter bound by `owner`.
    ///
    /// # Panics
    ///
    /// Panics if a declaration binds more than `u16::MAX` parameters.
    #[must_use]
    pub fn new(owner: impl Into<ParamOwner>, index: usize) -> Self {
        Self {
            owner: owner.into(),
            index: u16::try_from(index).expect("more than u16::MAX type parameters on one item"),
        }
    }

    /// Whether this is a trait's implicit `Self`.
    #[must_use]
    pub const fn is_receiver(self) -> bool {
        self.index == u16::MAX
    }

    /// The source declaration binding this parameter, when a source item binds it.
    #[must_use]
    pub const fn declaration_owner(self) -> Option<DefId> {
        self.owner.declaration()
    }
}

/// The compiler predicates: marker traits the compiler decides structurally.
/// None has a source declaration; each is one sourceless row minted when the
/// table is created and bound in the prelude by its spelling, so a user trait
/// spelled like a predicate is a different identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Predicate {
    Send,
    Sync,
    Copy,
    Clone,
    Eq,
    PartialOrd,
    Ord,
    Num,
    Hash,
    Debug,
    Decode,
    Encode,
    Serializable,
    Resource,
}

impl Predicate {
    pub const ALL: [Self; 14] = [
        Self::Send,
        Self::Sync,
        Self::Copy,
        Self::Clone,
        Self::Eq,
        Self::PartialOrd,
        Self::Ord,
        Self::Num,
        Self::Hash,
        Self::Debug,
        Self::Decode,
        Self::Encode,
        Self::Serializable,
        Self::Resource,
    ];

    /// Predicates that may accompany a trait without adding method slots.
    pub(crate) const fn is_object_bound(self) -> bool {
        matches!(self, Self::Send | Self::Sync | Self::Clone)
    }

    /// The prelude spelling the predicate is bound under.
    #[must_use]
    pub const fn spelling(self) -> &'static str {
        match self {
            Self::Send => "Send",
            Self::Sync => "Sync",
            Self::Copy => "Copy",
            Self::Clone => "Clone",
            Self::Eq => "Eq",
            Self::PartialOrd => "PartialOrd",
            Self::Ord => "Ord",
            Self::Num => "Num",
            Self::Hash => "Hash",
            Self::Debug => "Debug",
            Self::Decode => "Decode",
            Self::Encode => "Encode",
            Self::Serializable => "Serializable",
            Self::Resource => "Resource",
        }
    }
}

/// The std declarations the compiler constructs types of without resolving
/// a spelling: the actor delivery protocol, the uninhabited
/// `Never` and the collection cursors. Each has one row minted when the table
/// is created, which the source declaration adopts when it is inventoried, so
/// a type the compiler builds and the type the source names are one identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum KnownDecl {
    ActorError,
    StartError,
    OffloadError,
    Never,
    ActorMailbox,
    ActorPolicy,
    Message,
    SendFailure,
    Delivery,
    OnFull,
    RejectSend,
    DeclaredSend,
    ActorRequest,
    ActorRequestOwner,
    ActorRequestAdmission,
    VecIter,
    HashMapIter,
    NodeConfig,
    LinkPartition,
    SourceLocation,
    ActorId,
    Caller,
    TraceId,
    SpanId,
    TraceContext,
    MetaKey,
    Call,
    Outcome,
    PeerSession,
    ServiceExport,
    Publication,
    Visibility,
    ActorTimerMailbox,
    Timer,
    SemaphoreHandle,
    NetConnection,
    NetListener,
    TlsStream,
    ReadFile,
    WriteFile,
    ReadDir,
    WriteDir,
    WebSocketServer,
    WebSocketConnection,
    HttpServer,
    HttpRequest,
    HttpResponse,
    HttpUpload,
    QuicEndpoint,
    QuicConnection,
    QuicStream,
    SmtpConnection,
    FileReadStream,
    ProtoMessageHandle,
    QuicEventHandle,
    TlsReadFfiResult,
    TlsWriteFfiResult,
    RegexPatternHandle,
    StreamPair,
    Utf8Error,
    IoError,
}

impl KnownDecl {
    pub const ALL: [Self; 61] = [
        Self::ActorError,
        Self::StartError,
        Self::OffloadError,
        Self::Never,
        Self::ActorMailbox,
        Self::ActorPolicy,
        Self::Message,
        Self::SendFailure,
        Self::Delivery,
        Self::OnFull,
        Self::RejectSend,
        Self::DeclaredSend,
        Self::ActorRequest,
        Self::ActorRequestOwner,
        Self::ActorRequestAdmission,
        Self::VecIter,
        Self::HashMapIter,
        Self::NodeConfig,
        Self::LinkPartition,
        Self::SourceLocation,
        Self::ActorId,
        Self::Caller,
        Self::TraceId,
        Self::SpanId,
        Self::TraceContext,
        Self::MetaKey,
        Self::Call,
        Self::Outcome,
        Self::PeerSession,
        Self::ServiceExport,
        Self::Publication,
        Self::Visibility,
        Self::ActorTimerMailbox,
        Self::Timer,
        Self::SemaphoreHandle,
        Self::NetConnection,
        Self::NetListener,
        Self::TlsStream,
        Self::ReadFile,
        Self::WriteFile,
        Self::ReadDir,
        Self::WriteDir,
        Self::WebSocketServer,
        Self::WebSocketConnection,
        Self::HttpServer,
        Self::HttpRequest,
        Self::HttpResponse,
        Self::HttpUpload,
        Self::QuicEndpoint,
        Self::QuicConnection,
        Self::QuicStream,
        Self::SmtpConnection,
        Self::FileReadStream,
        Self::ProtoMessageHandle,
        Self::QuicEventHandle,
        Self::TlsReadFfiResult,
        Self::TlsWriteFfiResult,
        Self::RegexPatternHandle,
        Self::StreamPair,
        Self::Utf8Error,
        Self::IoError,
    ];

    /// The declaration's canonical path in the standard library.
    #[must_use]
    pub const fn path(self) -> &'static str {
        match self {
            Self::SourceLocation => "std.builtins.SourceLocation",
            Self::ActorError => "std.builtins.ActorError",
            Self::OffloadError => "std.builtins.OffloadError",
            Self::StartError => "std.builtins.StartError",
            Self::Never => "std.builtins.Never",
            Self::ActorMailbox => "std.builtins.ActorMailbox",
            Self::ActorTimerMailbox => "std.builtins.ActorTimerMailbox",
            Self::Timer => "std.builtins.Timer",
            Self::SemaphoreHandle => "std.semaphore.SemaphoreHandle",
            Self::ActorPolicy => "std.builtins.ActorPolicy",
            Self::Message => "std.builtins.Message",
            Self::SendFailure => "std.builtins.SendFailure",
            Self::Delivery => "std.builtins.Delivery",
            Self::OnFull => "std.builtins.OnFull",
            Self::RejectSend => "std.builtins.RejectSend",
            Self::DeclaredSend => "std.builtins.DeclaredSend",
            Self::ActorRequest => "std.builtins.ActorRequest",
            Self::ActorRequestOwner => "std.builtins.ActorRequestOwner",
            Self::ActorRequestAdmission => "std.builtins.ActorRequestAdmission",
            Self::VecIter => "std.builtins.VecIter",
            Self::HashMapIter => "std.builtins.HashMapIter",
            Self::NodeConfig => "std.builtins.NodeConfig",
            Self::LinkPartition => "std.link_monitor.LinkPartition",
            Self::ActorId => "std.builtins.ActorId",
            Self::Caller => "std.builtins.Caller",
            Self::TraceId => "std.builtins.TraceId",
            Self::SpanId => "std.builtins.SpanId",
            Self::TraceContext => "std.builtins.TraceContext",
            Self::MetaKey => "std.builtins.MetaKey",
            Self::Call => "std.builtins.Call",
            Self::Outcome => "std.builtins.Outcome",
            Self::PeerSession => "std.net.PeerSession",
            Self::ServiceExport => "std.net.Export",
            Self::Publication => "std.builtins.Publication",
            Self::Visibility => "std.builtins.Visibility",
            Self::NetConnection => "std.net.Connection",
            Self::NetListener => "std.net.Listener",
            Self::TlsStream => "std.net.tls.TlsStream",
            Self::ReadFile => "std.fs.ReadFile",
            Self::WriteFile => "std.fs.WriteFile",
            Self::ReadDir => "std.fs.ReadDir",
            Self::WriteDir => "std.fs.WriteDir",
            Self::WebSocketServer => "std.net.websocket.Server",
            Self::WebSocketConnection => "std.net.websocket.Conn",
            Self::HttpServer => "std.net.http.server.Server",
            Self::HttpRequest => "std.net.http.server.Request",
            Self::HttpResponse => "std.net.http.client.Response",
            Self::HttpUpload => "std.net.http.client.Upload",
            Self::QuicEndpoint => "std.net.quic.QUICEndpoint",
            Self::QuicConnection => "std.net.quic.QUICConnection",
            Self::QuicStream => "std.net.quic.QUICStream",
            Self::SmtpConnection => "std.net.smtp.Conn",
            Self::FileReadStream => "std.fs.FileReadStream",
            Self::ProtoMessageHandle => "std.encoding.protobuf.MessageHandle",
            Self::QuicEventHandle => "std.net.quic.QUICEventHandle",
            Self::TlsReadFfiResult => "std.net.tls.TlsReadFfiResult",
            Self::TlsWriteFfiResult => "std.net.tls.TlsWriteFfiResult",
            Self::RegexPatternHandle => "std.text.regex.PatternHandle",
            Self::StreamPair => "std.stream.StreamPair",
            Self::Utf8Error => "std.encoding.utf8.Utf8Error",
            Self::IoError => "std.fs.IoError",
        }
    }

    fn leaf(self) -> &'static str {
        self.path()
            .rsplit('.')
            .next()
            .expect("known declaration has a name")
    }

    /// The source row is reserved for the standard library. A module with
    /// the same name outside the std package gets its own nominal identity.
    fn requires_std_package(self) -> bool {
        matches!(self, Self::SemaphoreHandle) || self as usize >= Self::NetConnection as usize
    }

    /// The nominal identity of this declaration in every table.
    #[must_use]
    pub fn nominal(self) -> NominalId {
        NominalId::from_minted_declaration(DefTable::known(self))
    }

    /// The type head of this declaration. The collection cursors are
    /// compiler builtins whose layout the std declaration supplies.
    #[must_use]
    pub fn head(self) -> crate::TypeHead {
        match self {
            Self::VecIter => crate::TypeHead::Builtin(crate::BuiltinType::VecIter),
            Self::HashMapIter => crate::TypeHead::Builtin(crate::BuiltinType::HashMapIter),
            _ => crate::TypeHead::Nominal(crate::NominalHead::new(self.nominal(), self.path())),
        }
    }

    /// The known declaration a builtin cursor is declared as.
    #[must_use]
    pub fn of_builtin(builtin: crate::BuiltinType) -> Option<Self> {
        match builtin {
            crate::BuiltinType::VecIter => Some(Self::VecIter),
            crate::BuiltinType::HashMapIter => Some(Self::HashMapIter),
            _ => None,
        }
    }

    /// The known declaration a nominal identity is, when it is one.
    #[must_use]
    pub fn of(nominal: NominalId) -> Option<Self> {
        Self::ALL
            .get(
                nominal
                    .declaration()
                    .index()
                    .checked_sub(Predicate::ALL.len())?,
            )
            .copied()
    }
}

/// Interned handle for one source module, independent of how the module was
/// reached (root unit, import, alias, dual-import). Index into the owning
/// [`DefTable`]; meaningless across tables.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ModuleId(u32);

impl ModuleId {
    pub(crate) fn library_slot(slot: usize) -> Self {
        Self(u32::try_from(slot).expect("library module slot fits u32"))
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PackageOrigin {
    Compilation,
    StandardLibrary,
    Manifest(PathBuf),
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct ModuleEntry {
    /// Whether this path was established by module ownership, rather than a private root identity.
    portable: bool,
    /// Canonical dotted render (`std.process`, `mymod`). For every graph
    /// module this is its canonical dotted path; for the root unit it is the
    /// identity the same file would carry when imported (its file stem), so
    /// root and import compiles of one source mint one spelling.
    canonical_path: String,
    /// The interned source this identity was minted from, when it has one.
    /// Diagnostics that must name the actual FILE — a directory module's peer
    /// files share one assembled render — read it back here.
    canonical_source: Option<PathBuf>,
    package: PackageOrigin,
}

const SYNTHETIC_ROOT_PATH: &str = "#synthetic-root";

/// One declaration row.
#[derive(Debug, Clone, PartialEq, Eq)]
struct DefRow {
    /// Display leaf: the declared spelling.
    name: Ident,
    kind: DeclarationKind,
    /// The source module the declaration occurs in; `None` for sourceless
    /// rows (builtin predicates, materialized trait defaults).
    module: Option<ModuleId>,
    /// The declaration this one is a member of: a method's type, trait or
    /// actor, a machine's states and events, a state's entry and exit hooks.
    owner: Option<DefId>,
    /// The occurrence that established the row; `None` when sourceless.
    site: Option<DeclarationOccurrence>,
    /// The canonical render linker symbols and diagnostics derive from. Kept
    /// verbatim as the checker spelled it, so symbols are independent of row
    /// order.
    path: String,
}

/// Keep the four-byte identity used throughout the compiler. The low half
/// of the address space holds the compiler catalogue (slot zero) followed
/// by one slot per library file. The upper half belongs to the program.
/// Only rows actually minted occupy storage.
const PROGRAM_START: u32 = 1 << 31;
const SLOT_SIZE: u32 = 1 << 16;
// Imports may need extra names for foreign symbols. They must not shift
// the file's own later declarations, including generated Display methods.
const MIRROR_START: u32 = SLOT_SIZE / 2;

#[derive(Clone, PartialEq, Eq, Default)]
struct Definitions {
    catalogue: Rows<DefRow>,
    library: Vec<Rows<DefRow>>,
    mirrors: rustc_hash::FxHashMap<u32, Rows<DefRow>>,
    program: Rows<DefRow>,
    order: Rows<DefId>,
}

impl Definitions {
    fn reserve(&mut self, files: usize) {
        assert!(
            files < (PROGRAM_START / SLOT_SIZE) as usize,
            "standard library exceeds the limit of 32,767 source files"
        );
        self.library.resize_with(files, Rows::default);
    }

    fn freeze(&mut self) {
        self.catalogue.freeze();
        for rows in self.library.iter_mut().chain(self.mirrors.values_mut()) {
            if !rows.is_empty() {
                rows.freeze();
            }
        }
        self.order.freeze();
    }

    fn push(&mut self, module: Option<ModuleId>, row: DefRow) -> DefId {
        let (base, rows, capacity) = match module {
            None => (0, &mut self.catalogue, SLOT_SIZE),
            Some(ModuleId(slot)) if (slot as usize) < self.library.len() => {
                let base = (slot + 1) * SLOT_SIZE;
                if row.kind == DeclarationKind::ExternFunction
                    && row.site.is_some_and(|site| site.span().is_empty())
                {
                    (
                        base + MIRROR_START,
                        self.mirrors.entry(slot).or_default(),
                        SLOT_SIZE - MIRROR_START,
                    )
                } else {
                    (base, &mut self.library[slot as usize], MIRROR_START)
                }
            }
            Some(_) => (PROGRAM_START, &mut self.program, PROGRAM_START),
        };
        let offset = u32::try_from(rows.len()).expect("declaration count exceeds u32");
        assert!(
            offset < capacity,
            "declaration limit of {capacity} exceeded in {module:?} at {}",
            row.path
        );
        let id = DefId(base + offset);
        rows.push(row);
        self.order.push(id);
        id
    }

    fn locate(&self, id: DefId) -> Option<(&Rows<DefRow>, usize)> {
        if id.0 >= PROGRAM_START {
            return Some((&self.program, (id.0 - PROGRAM_START) as usize));
        }
        let slot = id.0 / SLOT_SIZE;
        let offset = id.0 % SLOT_SIZE;
        if slot != 0 && offset >= MIRROR_START {
            return Some((
                self.mirrors.get(&(slot - 1))?,
                (offset - MIRROR_START) as usize,
            ));
        }
        let rows = if slot == 0 {
            &self.catalogue
        } else {
            self.library.get((slot - 1) as usize)?
        };
        Some((rows, (id.0 % SLOT_SIZE) as usize))
    }

    fn row(&self, id: DefId) -> &DefRow {
        let (rows, index) = self
            .locate(id)
            .expect("declaration outside the library inventory");
        &rows[index]
    }

    fn iter(&self) -> impl Iterator<Item = &DefRow> {
        self.order.iter().map(|&id| self.row(id))
    }
}

impl std::fmt::Debug for Definitions {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

/// A source file contributes a contiguous group of authored rows and the
/// indexes used to find them. Generated declarations follow in the same slot.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct SourceRows {
    rows: Rows<DefRow>,
    known: Vec<(DefId, Arc<DefRow>)>,
    by_occurrence: LayeredMap<DeclarationOccurrence, DefId>,
    by_path: LayeredMap<String, DefId>,
    members: LayeredMap<(DefId, Symbol), Vec<DefId>>,
    restricted: LayeredMap<DefId, hew_parser::ast::Visibility>,
    private_record_fields: LayeredMap<NominalId, PrivateRecordFields>,
    builtins: LayeredMap<crate::BuiltinType, DefId>,
}

impl SourceRows {
    pub(crate) fn known_ids(&self) -> impl Iterator<Item = DefId> + '_ {
        self.known.iter().map(|(id, _)| *id)
    }
}

/// Source impl block and trait method slot of a materialized default.
type DefaultBodyKey = (DefId, DefId);

/// State of an ordinary standard-library body eligible for demand checking.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StdBody {
    Deferred {
        module: hew_parser::module::ModulePath,
        item: usize,
    },
    Checked,
}

/// The per-compilation declaration table: the single minting authority for
/// module and declaration identity. The checker owns it mutably while it
/// inventories the program and publishes it as `TypeCheckOutput.defs`;
/// every later stage reads the same `Arc`.
#[derive(Clone, PartialEq, Eq)]
pub struct DefTable {
    pub(crate) std_bodies: HashMap<DefId, StdBody>,
    pub(crate) library_files: hew_parser::module::LibraryFiles,
    modules: Rows<Option<ModuleEntry>>,
    pub(crate) source_namespace: crate::module_registry::SourceNamespace,
    module_by_source: LayeredMap<PathBuf, ModuleId>,
    module_by_path: LayeredMap<String, ModuleId>,
    root: Option<ModuleId>,
    defs: Definitions,
    sources: HashMap<ModuleId, Arc<SourceRows>>,
    by_occurrence: LayeredMap<DeclarationOccurrence, DefId>,
    /// TRANSITION: WHY string-keyed lookups still query by rendered path.
    /// WHEN every consumer resolves through `Scope::resolve` IDs. WHAT delete
    /// `by_path` and key every consumer by `DefId`.
    by_path: LayeredMap<String, DefId>,
    builtin_callables: HashMap<Symbol, DefId>,
    /// The compiler callable each `std.builtins` declaration documents.
    documented_callables: HashMap<DefId, DefId>,
    default_bodies: HashMap<DefaultBodyKey, DefId>,
    /// The shared sourceless protocol selected for lambda actor calls.
    lambda_actor_protocol: Option<DefId>,
    /// The std declaration each compiler builtin with a source declaration
    /// is (`CrashInfo` is `std.failure.CrashInfo`), bound when that
    /// declaration is established.
    builtin_declarations: LayeredMap<crate::BuiltinType, DefId>,
    /// Each owner's members by declared name; the first declaration of a
    /// name wins, and a duplicate is reported by the checker.
    members: LayeredMap<(DefId, Symbol), Vec<DefId>>,
    /// The declared visibility of source items that are not `pub`.
    restricted: LayeredMap<DefId, hew_parser::ast::Visibility>,
    /// Module namespace and declaration spans for explicitly private record fields.
    private_record_fields: LayeredMap<NominalId, PrivateRecordFields>,
}

impl std::fmt::Debug for DefTable {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Print the authoritative rows in identity order. Lookup indexes repeat
        // those rows and their randomized iteration would destabilize IR dumps.
        f.debug_struct("DefTable")
            .field("modules", &self.modules)
            .field("root", &self.root)
            .field("defs", &self.defs)
            .finish_non_exhaustive()
    }
}

impl Default for DefTable {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct PrivateRecordFields {
    namespace: Option<ModuleId>,
    fields: HashMap<Symbol, hew_parser::ast::Span>,
}

const _: () = {
    let mut i = 0;
    while i < Predicate::ALL.len() {
        assert!(Predicate::ALL[i] as usize == i);
        i += 1;
    }
    let mut j = 0;
    while j < KnownDecl::ALL.len() {
        assert!(KnownDecl::ALL[j] as usize == j);
        j += 1;
    }
};

impl DefTable {
    /// Checked range for the local IDs of a library body. The upper
    /// half of the address space belongs to program and synthetic items.
    ///
    /// # Panics
    /// Panics when a file exceeds the number of supported HIR body slots.
    #[must_use]
    pub fn library_body_range(&self, id: DefId) -> Option<std::ops::Range<u32>> {
        const ROWS: u32 = 4096;
        let (file, row) = id.library_row()?;
        assert!(
            row < ROWS,
            "library file exceeds {ROWS} HIR body slots at {}",
            self.path(id)
        );
        let files =
            u32::try_from(self.library_files.reserved()).expect("reserved library count fits u32");
        let width = PROGRAM_START / files.next_power_of_two() / ROWS;
        let start = (file.0 * ROWS + row) * width;
        Some(start..start + width)
    }

    pub(crate) fn reserve_library(&mut self, files: hew_parser::module::LibraryFiles) {
        self.defs.reserve(files.reserved());
        for _ in 0..files.reserved() {
            self.modules.push(None);
        }
        self.library_files = files;
    }

    pub(crate) fn into_source_rows(mut self, module: ModuleId) -> SourceRows {
        let mut rows = std::mem::take(&mut self.defs.library[module.0 as usize]);
        rows.freeze();
        let known = self
            .defs
            .catalogue
            .iter()
            .enumerate()
            .filter(|(_, row)| row.module == Some(module))
            .map(|(index, row)| {
                (
                    DefId(u32::try_from(index).expect("catalogue slot")),
                    Arc::new(row.clone()),
                )
            })
            .collect();
        SourceRows {
            rows,
            known,
            by_occurrence: self.by_occurrence,
            by_path: self.by_path,
            members: self.members,
            restricted: self.restricted,
            private_record_fields: self.private_record_fields,
            builtins: self.builtin_declarations,
        }
    }

    pub(crate) fn has_embedded_rows(&self, file: ModuleId) -> bool {
        self.defs
            .library
            .get(file.0 as usize)
            .is_some_and(|rows| !rows.is_empty())
            && !self.has_source_rows(file)
    }

    pub(crate) fn has_source_rows(&self, module: ModuleId) -> bool {
        self.sources.contains_key(&module)
    }

    pub(crate) fn attach_source(&mut self, module: ModuleId, source: &Arc<SourceRows>) {
        let rows = &mut self.defs.library[module.0 as usize];
        assert_eq!(
            rows.len(),
            0,
            "source inventory precedes generated declarations"
        );
        *rows = source.rows.clone();
        let base = (module.0 + 1) * SLOT_SIZE;
        for index in 0..u32::try_from(rows.len()).expect("module slot") {
            self.defs.order.push(DefId(base + index));
        }
        for (id, row) in &source.known {
            self.defs.catalogue.adopt_shared(id.index(), row);
        }
        for (&builtin, &id) in source.builtins.iter() {
            self.bind_builtin_declaration(builtin, id);
        }
        self.sources.insert(module, Arc::clone(source));
    }

    fn source_rows(&self, id: DefId) -> Option<&SourceRows> {
        let module = id
            .library_owner()
            .or_else(|| (id.0 < SLOT_SIZE).then(|| self.module(id)).flatten())?;
        self.sources.get(&module).map(AsRef::as_ref)
    }

    fn module_entry(&self, id: ModuleId) -> &ModuleEntry {
        self.modules[id.0 as usize]
            .as_ref()
            .expect("a minted module has a source slot")
    }

    fn module_entry_mut(&mut self, id: ModuleId) -> &mut ModuleEntry {
        self.modules
            .adopt(id.0 as usize)
            .as_mut()
            .expect("a minted module has a source slot")
    }

    /// Span files start at one and library slots at zero. Generated items
    /// and directory peers can have a different lexical owner, so only use
    /// the shortcut when the exact canonical source matches the active file.
    pub(crate) fn module_at_source(&self, index: u32, path: &Path) -> Option<ModuleId> {
        if let Some(slot) = index
            .checked_sub(1)
            .filter(|&i| (i as usize) < self.defs.library.len())
        {
            if let Some(entry) = &self.modules[slot as usize] {
                if entry
                    .canonical_source
                    .as_ref()
                    .is_some_and(|p| p.as_os_str() == path.as_os_str())
                {
                    return Some(ModuleId(slot));
                }
            }
        }
        self.module_for_source(path)
    }

    /// Seal the source inventory before any request owns a root or body.
    pub(crate) fn freeze(&mut self) {
        self.modules.freeze();
        self.defs.freeze();
        self.module_by_source.freeze();
        self.module_by_path.freeze();
        self.by_occurrence.freeze();
        self.by_path.freeze();
        self.members.freeze();
        self.restricted.freeze();
        self.private_record_fields.freeze();
        self.builtin_declarations.freeze();
    }

    /// A body-dependent query on a declaration outside the checked graph
    /// means its consumer failed to record a demand.
    ///
    /// # Panics
    /// Panics on a deferred declaration.
    pub fn require_checked_body(&self, id: DefId) {
        assert!(
            !matches!(self.std_body(id), Some(StdBody::Deferred { .. })),
            "compiler requested facts for deferred standard-library body {}",
            self.path(id)
        );
    }

    /// Only declarations admitted to demand checking have an entry.
    #[must_use]
    pub fn std_body(&self, id: DefId) -> Option<&StdBody> {
        self.std_bodies.get(&id)
    }

    /// An empty table holding the compiler predicates and known `std.builtins` rows.
    #[must_use]
    pub fn new() -> Self {
        let mut table = Self {
            std_bodies: HashMap::default(),
            library_files: hew_parser::module::LibraryFiles::default(),
            modules: Rows::default(),
            source_namespace: crate::module_registry::SourceNamespace::Filesystem,
            module_by_source: LayeredMap::default(),
            module_by_path: LayeredMap::default(),
            root: None,
            defs: Definitions::default(),
            sources: HashMap::default(),
            by_occurrence: LayeredMap::default(),
            restricted: LayeredMap::default(),
            private_record_fields: LayeredMap::default(),
            by_path: LayeredMap::default(),
            builtin_callables: HashMap::default(),
            documented_callables: HashMap::default(),
            default_bodies: HashMap::default(),
            lambda_actor_protocol: None,
            builtin_declarations: LayeredMap::default(),
            members: LayeredMap::default(),
        };
        for predicate in Predicate::ALL {
            table.push_row(DefRow {
                name: Ident::new(predicate.spelling()),
                kind: DeclarationKind::Trait,
                module: None,
                owner: None,
                site: None,
                path: predicate.spelling().to_string(),
            });
        }
        for known in KnownDecl::ALL {
            let id = table.push_row(DefRow {
                name: Ident::new(known.leaf()),
                kind: DeclarationKind::Type,
                module: None,
                owner: None,
                site: None,
                path: known.path().to_string(),
            });
            table.by_path.insert(known.path().to_string(), id);
        }
        table
    }

    /// A binder owned by a closed compiler builtin type catalogue.
    ///
    /// # Panics
    /// Panics for a builtin without generic catalogue parameters.
    #[must_use]
    pub fn builtin_parameter(
        builtin: crate::BuiltinType,
        index: usize,
        spelling: &str,
    ) -> crate::ParamHead {
        use crate::BuiltinType;
        assert!(
            matches!(
                builtin,
                BuiltinType::Vec
                    | BuiltinType::HashMap
                    | BuiltinType::HashSet
                    | BuiltinType::HashMapIter
                    | BuiltinType::VecIter
                    | BuiltinType::Option
                    | BuiltinType::Result
                    | BuiltinType::Generator
                    | BuiltinType::Rc
                    | BuiltinType::Weak
                    | BuiltinType::Range
                    | BuiltinType::Stream
                    | BuiltinType::Sink
            ),
            "builtin has no generic catalogue binder owner"
        );
        crate::ParamHead::new(
            TypeParamId::new(ParamOwner::Builtin(builtin), index),
            Symbol::intern(spelling),
        )
    }

    /// Intern a compiler-provided callable at its registration boundary.
    pub(crate) fn builtin_callable(&mut self, name: &str) -> DefId {
        let symbol = Symbol::intern(name);
        if let Some(&id) = self.builtin_callables.get(&symbol) {
            return id;
        }
        let id = self.push_row(DefRow {
            name: Ident::from_symbol(symbol),
            kind: DeclarationKind::Function,
            module: None,
            owner: None,
            site: None,
            path: format!("<builtin>.{name}"),
        });
        self.builtin_callables.insert(symbol, id);
        id
    }

    /// Resolve a spelling in the compiler callable catalogue.
    #[must_use]
    pub fn lookup_builtin_callable(&self, name: Symbol) -> Option<DefId> {
        self.builtin_callables.get(&name).copied()
    }

    /// Enumerate callable catalogue declarations for name completion.
    pub fn builtin_callables(&self) -> impl Iterator<Item = (Symbol, DefId)> + '_ {
        self.builtin_callables.iter().map(|(&name, &id)| (name, id))
    }

    /// Record that a `std.builtins` source declaration documents a compiler
    /// callable.
    pub(crate) fn document_callable(&mut self, source: DefId, callable: DefId) {
        self.documented_callables.insert(source, callable);
    }

    /// The callable a declaration names: the compiler callable a
    /// `std.builtins` declaration documents, or the declaration itself.
    #[must_use]
    pub fn callable(&self, declaration: DefId) -> DefId {
        self.documented_callables
            .get(&declaration)
            .copied()
            .unwrap_or(declaration)
    }

    pub(crate) fn is_builtin_callable(&self, id: DefId) -> bool {
        self.contains(id)
            && self.module(id).is_none()
            && self.lookup_builtin_callable(self.name(id)) == Some(id)
    }

    /// The row of a known `std.builtins` declaration: known rows follow the
    /// predicates, in [`KnownDecl::ALL`] order.
    ///
    /// # Panics
    ///
    /// Never: the fixed rows number far below `u32::MAX`.
    #[must_use]
    pub fn known(known: KnownDecl) -> DefId {
        DefId(u32::try_from(Predicate::ALL.len()).expect("fixed row count fits u32") + known as u32)
    }

    /// The row of a compiler predicate: the predicates are the leading rows
    /// of every table, in [`Predicate::ALL`] order.
    ///
    /// # Panics
    ///
    /// Never: the fixed rows number far below `u32::MAX`.
    #[must_use]
    pub fn predicate(predicate: Predicate) -> DefId {
        DefId(predicate as u32)
    }

    /// The predicate a definition is, when it is one.
    #[must_use]
    pub fn as_predicate(id: DefId) -> Option<Predicate> {
        Predicate::ALL.get(id.0 as usize).copied()
    }

    fn push_row(&mut self, row: DefRow) -> DefId {
        self.push_in(row.module, row)
    }

    fn push_in(&mut self, module: Option<ModuleId>, row: DefRow) -> DefId {
        let member = row.owner.map(|owner| (owner, row.name.name));
        let id = self.defs.push(module, row);
        if let Some(key) = member {
            self.members.extend_value(key).push(id);
        }
        id
    }

    /// The member of `owner` declared as `name`: a method, a receive
    /// handler, a machine state.
    #[must_use]
    pub fn member(&self, owner: DefId, name: Symbol) -> Option<DefId> {
        self.named_members(owner, name).next()
    }

    /// The member of `owner` declared as `name` with `kind`.
    #[must_use]
    pub fn member_of_kind(
        &self,
        owner: DefId,
        name: Symbol,
        kind: DeclarationKind,
    ) -> Option<DefId> {
        self.named_members(owner, name)
            .find(|member| self.kind(*member) == kind)
    }

    fn named_members(&self, owner: DefId, name: Symbol) -> impl Iterator<Item = DefId> + '_ {
        let key = (owner, name);
        self.source_rows(owner)
            .and_then(|unit| unit.members.get(&key))
            .into_iter()
            .chain(self.members.get(&key))
            .flatten()
            .copied()
    }

    /// Every member of `owner` declared with `kind`, in no fixed order.
    pub fn members_of_kind(
        &self,
        owner: DefId,
        kind: DeclarationKind,
    ) -> impl Iterator<Item = DefId> + '_ {
        self.source_rows(owner)
            .into_iter()
            .flat_map(|unit| unit.members.iter())
            .chain(self.members.iter())
            .filter(move |((member_owner, _), _)| *member_owner == owner)
            .flat_map(|(_, members)| members.iter().copied())
            .filter(move |member| self.kind(*member) == kind)
    }

    fn row(&self, id: DefId) -> &DefRow {
        self.defs.row(id)
    }

    /// Record a source item's declared visibility.
    pub(crate) fn set_visibility(&mut self, id: DefId, visibility: hew_parser::ast::Visibility) {
        if self.visibility(id) != visibility {
            self.restricted.insert(id, visibility);
        }
    }

    /// A declaration's visibility; sourceless rows and members are public.
    #[must_use]
    pub fn visibility(&self, id: DefId) -> hew_parser::ast::Visibility {
        self.restricted
            .get(&id)
            .or_else(|| self.source_rows(id)?.restricted.get(&id))
            .copied()
            .unwrap_or(hew_parser::ast::Visibility::Pub)
    }

    pub(crate) fn register_record_field_visibility(
        &mut self,
        declaration: DefId,
        namespace: Option<ModuleId>,
        body: &[hew_parser::ast::TypeBodyItem],
    ) {
        let fields: HashMap<_, _> = body
            .iter()
            .filter_map(|item| match item {
                hew_parser::ast::TypeBodyItem::Field {
                    name,
                    private_span: Some(span),
                    ..
                } => Some((name.name, span.clone())),
                _ => None,
            })
            .collect();
        if !fields.is_empty() {
            self.private_record_fields.insert(
                NominalId::of_declaration(declaration),
                PrivateRecordFields { namespace, fields },
            );
        }
    }

    /// For a private field outside the accessing module namespace, return its
    /// declaration span. Unmarked fields follow the accessibility of the type.
    #[must_use]
    pub fn inaccessible_record_field(
        &self,
        nominal: NominalId,
        name: &str,
        accessor: Option<ModuleId>,
    ) -> Option<&hew_parser::ast::Span> {
        let private = self.private_record_fields.get(&nominal).or_else(|| {
            self.source_rows(nominal.declaration())?
                .private_record_fields
                .get(&nominal)
        })?;
        if self.visibility_access_allowed(
            private.namespace,
            accessor,
            hew_parser::ast::Visibility::Private,
        ) {
            return None;
        }
        private.fields.get(&Symbol::intern(name))
    }

    /// Whether a declaration with this visibility is accessible across modules.
    #[must_use]
    pub fn visibility_access_allowed(
        &self,
        declaration: Option<ModuleId>,
        accessor: Option<ModuleId>,
        visibility: hew_parser::ast::Visibility,
    ) -> bool {
        use hew_parser::ast::Visibility;
        match visibility {
            Visibility::Pub => true,
            Visibility::Private => {
                matches!((declaration, accessor), (Some(owner), Some(here)) if owner == here)
            }
            Visibility::Package => {
                matches!((declaration, accessor), (Some(owner), Some(here)) if self.same_package(owner, here))
            }
        }
    }

    /// Whether two modules share the frontend's canonical package anchor.
    #[must_use]
    pub fn same_package(&self, a: ModuleId, b: ModuleId) -> bool {
        self.module_package(a) == self.module_package(b)
    }

    /// Whether a module belongs to the standard library, by the package
    /// anchor the checker assigned it.
    #[must_use]
    pub fn is_standard_library(&self, module: ModuleId) -> bool {
        self.module_package(module) == &PackageOrigin::StandardLibrary
    }

    pub(crate) fn module_package(&self, module: ModuleId) -> &PackageOrigin {
        &self.module_entry(module).package
    }

    pub(crate) fn set_module_package(&mut self, module: ModuleId, package: PackageOrigin) {
        if self.module_package(module) != &package {
            self.module_entry_mut(module).package = package;
        }
    }

    /// The declared spelling of a definition, for display.
    #[must_use]
    pub fn name(&self, id: DefId) -> Symbol {
        self.row(id).name.name
    }

    /// The canonical declaration path (`ma.T::m`). Linker symbols derive from
    /// it; nothing may parse it back into an identity.
    #[must_use]
    pub fn path(&self, id: DefId) -> &str {
        &self.row(id).path
    }

    /// Render a callable as written by its caller, without an impl's internal
    /// linkage discriminator. A supervisor's bootstrap, which runs its child
    /// arguments and bounds, is written as the supervisor. The selected
    /// declaration still owns its identity.
    #[must_use]
    pub fn callable_diagnostic_path(&self, id: DefId) -> std::borrow::Cow<'_, str> {
        match (self.kind(id), self.owner(id)) {
            (DeclarationKind::ImplMethod | DeclarationKind::DefaultImplMethod, Some(receiver)) => {
                format!("{}::{}", self.path(receiver), self.name(id)).into()
            }
            (DeclarationKind::SupervisorBootstrap, Some(supervisor)) => {
                self.path(supervisor).into()
            }
            // A blanket impl's receiver has no name to write.
            (DeclarationKind::ImplMethod | DeclarationKind::DefaultImplMethod, None)
                if self.path(id).starts_with(crate::ANY_RECEIVER) =>
            {
                self.name(id).to_string().into()
            }
            _ => self.path(id).into(),
        }
    }

    /// Render portable declaration ownership using module and member facts.
    #[must_use]
    pub fn dotted_declaration_path(&self, id: DefId) -> String {
        if let Some(owner) = self.owner(id) {
            return format!("{}.{}", self.dotted_declaration_path(owner), self.name(id));
        }
        match self.module(id) {
            Some(module) if self.module_entry(module).portable => {
                format!("{}.{}", self.module_path(module), self.name(id))
            }
            _ => self.name(id).to_string(),
        }
    }

    /// The diagnostic render of a definition: rendered from its owner chain
    /// without module qualification (`T::m`, `Shape`).
    #[must_use]
    pub fn display(&self, id: DefId) -> std::borrow::Cow<'_, str> {
        let row = self.row(id);
        match row.owner {
            None => std::borrow::Cow::Borrowed(crate::short_name(row.name.name.as_str())),
            Some(owner) => {
                let separator = if matches!(
                    row.kind,
                    DeclarationKind::MachineEventType
                        | DeclarationKind::ActorRequestType
                        | DeclarationKind::ActorResponseType
                        | DeclarationKind::ActorStreamType
                ) {
                    "."
                } else {
                    "::"
                };
                std::borrow::Cow::Owned(format!("{}{separator}{}", self.display(owner), row.name))
            }
        }
    }

    #[must_use]
    pub fn kind(&self, id: DefId) -> DeclarationKind {
        self.row(id).kind
    }

    /// The source module a definition occurs in; `None` when sourceless.
    #[must_use]
    pub fn module(&self, id: DefId) -> Option<ModuleId> {
        self.row(id).module
    }

    /// The definition this one is a member of.
    #[must_use]
    pub fn owner(&self, id: DefId) -> Option<DefId> {
        self.row(id).owner
    }

    /// The occurrence that established a definition; `None` when sourceless.
    #[must_use]
    pub fn site(&self, id: DefId) -> Option<DeclarationOccurrence> {
        self.row(id).site
    }

    /// The number of rows.
    #[must_use]
    pub fn len(&self) -> usize {
        self.defs.order.len()
    }

    /// Whether the table holds only the fixed predicate and known rows.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.defs.order.len() == Predicate::ALL.len() + KnownDecl::ALL.len()
    }

    /// Whether `self` holds every row of `base` and only appended rows. A
    /// known declaration `base` still held sourceless may have been adopted
    /// by its source; it keeps its identity and path.
    #[must_use]
    pub fn extends(&self, base: &DefTable) -> bool {
        self.len() >= base.len()
            && self
                .ids()
                .zip(base.ids())
                .all(|(id, original)| id == original)
            && self
                .defs
                .iter()
                .zip(base.defs.iter())
                .all(|(row, base_row)| {
                    row == base_row
                        || (base_row.site.is_none()
                            && row.name == base_row.name
                            && row.kind == base_row.kind
                            && row.owner == base_row.owner
                            && row.path == base_row.path)
                })
    }

    /// Every definition in mint order, skipping unimported library ranges.
    pub fn ids(&self) -> impl Iterator<Item = DefId> + '_ {
        self.defs.order.iter().copied()
    }

    /// Whether this table has a row at this identity.
    #[must_use]
    pub fn contains(&self, id: DefId) -> bool {
        self.defs
            .locate(id)
            .is_some_and(|(rows, index)| index < rows.len())
    }

    /// Mint (or resolve) the identity of a graph module with canonical dotted
    /// path `canonical_path`. Dedupe axis is the canonical source: a second
    /// spelling reaching the same source resolves to the existing identity.
    ///
    /// A render collision with a DIFFERENT source is disambiguated fail-closed
    /// (`#mod` suffix, appended until the render is genuinely unique), exactly
    /// as `mint_source_file_module` and `mint_root_module` do: returning the
    /// established identity would equate two distinct sources, and every
    /// declaration table keyed by the render would merge with it. Sourceless
    /// mints (compiler-owned surfaces such as `std.builtins`) keep the path as
    /// their only dedupe axis.
    pub(crate) fn mint_module(&mut self, canonical_path: &str, sources: &[PathBuf]) -> ModuleId {
        // Resolved imports revisit the same graph path on every edge.
        // Only a new spelling needs filesystem canonicalization.
        if let Some(id) = sources
            .first()
            .and_then(|path| self.module_by_source.get(path))
        {
            return *id;
        }
        let source_key = sources.first().map(|s| self.source_namespace.key(s));
        let Some(key) = source_key else {
            if let Some(existing) = self.module_by_path.get(canonical_path) {
                return *existing;
            }
            return self.insert_module(canonical_path.to_string(), None, true);
        };
        if let Some(existing) = self.module_by_source.get(&key) {
            return *existing;
        }
        let mut render = canonical_path.to_string();
        while let Some(established) = self.module_by_path.get(&render) {
            // A path minted without a source is a placeholder for this very
            // module; adopt it rather than splitting the render.
            if self.module_entry(*established).canonical_source.is_none() {
                let id = *established;
                self.module_entry_mut(id).canonical_source = Some(key.clone());
                self.module_by_source.insert(key, id);
                return id;
            }
            render.push_str("#mod");
        }
        self.insert_module(render, Some(key), true)
    }

    /// Mint the ROOT compilation unit's identity from its canonical source.
    ///
    /// Provenance invariance: if the root source is also reachable as a graph
    /// module (directly checking an importable file), the root REUSES that
    /// module's identity — the same declaration minted through either route
    /// carries one identity. Otherwise the render is the file stem, exactly
    /// the identity the file would carry when imported as a single-file
    /// module.
    ///
    /// String-keyed collision guard: while fn-sig registries remain
    /// string-keyed, a root stem that collides with a DIFFERENT module's
    /// dotted path would merge two key namespaces. Disambiguate with a
    /// `#root` suffix — `#` cannot appear in a dotted import path, and the
    /// root identity is never displayed (root diagnostics render bare leaves).
    ///
    /// Returns `None` when the root has no source (synthetic roots, unit-test
    /// programs without source paths). Callers must establish the explicit
    /// synthetic-root occurrence authority instead.
    pub(crate) fn mint_root_module(&mut self, sources: &[PathBuf]) -> Option<ModuleId> {
        let source = sources.first()?;
        let source_key = self.source_namespace.key(source);
        if let Some(existing) = self.module_by_source.get(&source_key) {
            self.root = Some(*existing);
            return self.root;
        }
        let stem = source.file_stem()?.to_str()?;
        if stem.is_empty() {
            return None;
        }
        let render: String = stem
            .chars()
            .map(|c| {
                if c.is_ascii_alphanumeric() || c == '_' {
                    c
                } else {
                    '_'
                }
            })
            .collect();
        let render = if self.module_by_path.get(&render).is_some() {
            format!("{render}#root")
        } else {
            render
        };
        let id = self.insert_module(render, Some(source_key), false);
        self.root = Some(id);
        self.root
    }

    /// Establish a non-colliding occurrence authority for a source-less root.
    /// Its display/canonical-name projection remains absent: the reserved
    /// path exists only to distinguish declaration occurrences.
    pub(crate) fn mint_synthetic_root(&mut self) -> ModuleId {
        if let Some(root) = self.root {
            return root;
        }
        let id = self.insert_module(SYNTHETIC_ROOT_PATH.to_string(), None, false);
        self.root = Some(id);
        id
    }

    fn insert_module(
        &mut self,
        canonical_path: String,
        canonical_source: Option<PathBuf>,
        portable: bool,
    ) -> ModuleId {
        let slot = canonical_source
            .as_deref()
            .and_then(|path| self.library_files.slot(path))
            .unwrap_or(self.modules.len());
        self.insert_module_at(canonical_path, canonical_source, portable, slot)
    }

    /// The compiler can supply methods before an import supplies the rest of
    /// their file. The placeholder must already have the file's reserved ID.
    pub(crate) fn embedded_slot(&self, name: &str) -> Option<usize> {
        let id = self.module_for_path(name)?;
        let slot = id.0 as usize;
        (slot < self.library_files.reserved() && self.module_source(id).is_none()).then_some(slot)
    }

    pub(crate) fn mint_embedded_module(
        &mut self,
        path: &str,
        roots: &[PathBuf],
        relative: &Path,
    ) -> ModuleId {
        if let Some(existing) = self.module_for_path(path) {
            return existing;
        }
        let slot = roots
            .iter()
            .find_map(|root| self.library_files.slot(&root.join(relative)))
            .or_else(|| self.library_files.slot(relative))
            .unwrap_or(self.modules.len());
        self.insert_module_at(path.to_owned(), None, true, slot)
    }

    fn insert_module_at(
        &mut self,
        canonical_path: String,
        canonical_source: Option<PathBuf>,
        portable: bool,
        slot: usize,
    ) -> ModuleId {
        let id = ModuleId(u32::try_from(slot).expect("more than u32::MAX modules in one compile"));
        if let Some(key) = canonical_source.clone() {
            self.module_by_source.insert(key, id);
        }
        self.module_by_path.insert(canonical_path.clone(), id);
        let entry = Some(ModuleEntry {
            portable,
            canonical_path,
            canonical_source,
            package: PackageOrigin::Compilation,
        });
        if slot == self.modules.len() {
            self.modules.push(entry);
        } else {
            debug_assert!(self.modules[slot].is_none());
            *self.modules.adopt(slot) = entry;
        }
        id
    }

    /// Mint (or resolve) the identity of one SOURCE FILE of a directory
    /// module. A directory module assembles its primary file plus every peer
    /// `.hew` file, and one file can be reached both as a peer and as its own
    /// imported module (`pkg/aaa.hew` via `import pkg` and via
    /// `import pkg.aaa`); the dedupe axis is the canonical source, so every
    /// route mints ONE identity for the file. When the file is not already a
    /// minted module's primary source, its render is `{assembler}.{stem}` —
    /// exactly the identity the file carries when imported directly. A render
    /// collision with a DIFFERENT module's path is disambiguated fail-closed
    /// (`#file` suffix, appended until the render is genuinely unique — a
    /// THIRD colliding file must not re-derive the second's suffixed render):
    /// a false split diagnoses loudly, a false merge would equate two
    /// declarations.
    pub(crate) fn mint_source_file_module(&mut self, assembler: &str, source: &Path) -> ModuleId {
        let source_key = self.source_namespace.key(source);
        if let Some(existing) = self.module_by_source.get(&source_key) {
            return *existing;
        }
        let stem: String = source
            .file_stem()
            .and_then(|stem| stem.to_str())
            .unwrap_or("file")
            .chars()
            .map(|c| {
                if c.is_ascii_alphanumeric() || c == '_' {
                    c
                } else {
                    '_'
                }
            })
            .collect();
        let mut render = format!("{assembler}.{stem}");
        while self.module_by_path.get(&render).is_some() {
            render.push_str("#file");
        }
        self.insert_module(render, Some(source_key), true)
    }

    /// Whether the paths in the file table identify files on the host.
    /// An embedded program can share a name with an unrelated local file.
    #[must_use]
    pub fn uses_filesystem_sources(&self) -> bool {
        self.source_namespace == crate::module_registry::SourceNamespace::Filesystem
    }

    /// The minted module identity of a canonical source file, when any mint
    /// recorded that source.
    #[must_use]
    pub fn module_for_source(&self, source: &Path) -> Option<ModuleId> {
        self.module_by_source
            // The module graph already resolves ordinary source paths. Reuse
            // that interned key; only an unfamiliar spelling needs another
            // filesystem canonicalization to find its established identity.
            .get(source)
            .or_else(|| {
                self.module_by_source
                    .get(&self.source_namespace.key(source))
            })
            .copied()
    }

    /// Resolve a graph module's canonical dotted path to its interned identity.
    #[must_use]
    pub fn module_for_path(&self, canonical_path: &str) -> Option<ModuleId> {
        self.module_by_path.get(canonical_path).copied()
    }

    /// Canonical dotted render of a source file's minted identity.
    #[must_use]
    pub fn module_path_for_source(&self, source: &Path) -> Option<&str> {
        self.module_for_source(source)
            .map(|id| self.module_path(id))
    }

    /// Every admitted module with its canonical render, in identity order.
    ///
    /// # Panics
    ///
    /// Never: `insert_module` refuses a table past `u32::MAX` modules.
    pub fn modules(&self) -> impl Iterator<Item = (ModuleId, &str)> + '_ {
        self.modules
            .iter()
            .enumerate()
            .filter_map(|(index, entry)| {
                Some((
                    ModuleId(u32::try_from(index).expect("module count fits the minted id range")),
                    entry.as_ref()?.canonical_path.as_str(),
                ))
            })
    }

    /// Canonical dotted render of a minted module.
    #[must_use]
    pub fn module_path(&self, id: ModuleId) -> &str {
        &self.module_entry(id).canonical_path
    }

    /// The root compilation unit's identity, when one was minted.
    #[must_use]
    pub fn root_module(&self) -> Option<ModuleId> {
        self.root
    }

    /// Canonical dotted render of the root unit, when one was minted.
    #[must_use]
    pub fn root_module_path(&self) -> Option<&str> {
        self.root
            .map(|id| self.module_path(id))
            .filter(|path| *path != SYNTHETIC_ROOT_PATH)
    }

    /// The source file a minted module identity was established from.
    #[must_use]
    pub fn module_source(&self, id: ModuleId) -> Option<&Path> {
        self.module_entry(id).canonical_source.as_deref()
    }

    /// The canonical render of a declaration in a syntax context.
    pub(crate) fn contextual_path(path: String, context: SyntaxContext) -> String {
        if context == SyntaxContext::ROOT {
            path
        } else {
            format!("{path}#{}", context.row())
        }
    }

    /// Render a chosen linkage namespace with the declaration's hygiene identity.
    #[must_use]
    pub fn linkage_name(&self, id: DefId, symbol: &str) -> String {
        Self::contextual_path(symbol.to_string(), self.row(id).name.ctx)
    }

    #[must_use]
    pub fn ident(&self, id: DefId) -> Ident {
        self.row(id).name
    }

    /// Establish exactly one identity for a source declaration.
    ///
    /// `name` is the declared spelling, `owner` the declaration it is a
    /// member of, and `path` the canonical render symbols derive from.
    /// Repeating the same claim is idempotent (the same source may be visited
    /// through multiple import routes). Every other claim is refused: a
    /// second spelling for an established occurrence would give one
    /// declaration two renders, and two different occurrences claiming one
    /// path would equate two declarations.
    pub(crate) fn declare(
        &mut self,
        occurrence: DeclarationOccurrence,
        name: hew_parser::ast::Ident,
        owner: Option<DefId>,
        path: impl Into<String>,
    ) -> Result<DefId, DeclarationIdentityError> {
        let source_path = path.into();
        let path = if let Some(owner) = owner {
            let parent = self.row(owner);
            let context_suffix = (parent.name.ctx != SyntaxContext::ROOT)
                .then(|| format!("#{}", parent.name.ctx.row()));
            let parent_unmarked = context_suffix
                .as_deref()
                .and_then(|suffix| parent.path.strip_suffix(suffix))
                .unwrap_or(&parent.path);
            if source_path.strip_prefix(&parent.path).is_some() {
                source_path
            } else if let Some(suffix) = source_path.strip_prefix(parent_unmarked) {
                format!("{}{suffix}", parent.path)
            } else {
                Self::contextual_path(source_path, name.ctx)
            }
        } else {
            Self::contextual_path(source_path, name.ctx)
        };
        if let Some(established) = self.declaration(occurrence) {
            if self.path(established) == path {
                return Ok(established);
            }
            return Err(DeclarationIdentityError::SecondSpelling {
                established: self.path(established).to_string(),
                conflicting: path,
            });
        }
        if let Some(established) = self.lookup_path(&path) {
            // A known declaration's pre-minted row is adopted by its source.
            let reserved_for_std = KnownDecl::of(NominalId::from_minted_declaration(established))
                .is_some_and(KnownDecl::requires_std_package)
                && !occurrence
                    .module()
                    .is_some_and(|module| self.is_standard_library(module));
            if self.row(established).site.is_none() && !reserved_for_std {
                let row = self.defs.catalogue.adopt(established.index());
                row.name = name;
                row.kind = occurrence.kind();
                row.module = occurrence.module();
                row.owner = owner;
                row.site = Some(occurrence);
                if let Some(owner) = owner {
                    self.members
                        .extend_value((owner, name.name))
                        .push(established);
                }
                self.by_occurrence.insert(occurrence, established);
                return Ok(established);
            }
            if let Some(established_occurrence) = self.site(established) {
                return Err(DeclarationIdentityError::PathAlreadyDeclared {
                    path,
                    established_occurrence,
                    conflicting_occurrence: occurrence,
                });
            }
        }
        let id = self.push_row(DefRow {
            name,
            kind: occurrence.kind(),
            module: occurrence.module(),
            owner,
            site: Some(occurrence),
            path: path.clone(),
        });
        self.by_occurrence.insert(occurrence, id);
        self.by_path.insert(path, id);
        Ok(id)
    }

    /// Record that `declaration` is the source declaration of `builtin`.
    pub(crate) fn bind_builtin_declaration(
        &mut self,
        builtin: crate::BuiltinType,
        declaration: DefId,
    ) {
        self.builtin_declarations.insert(builtin, declaration);
    }

    /// The source declaration of a compiler builtin, when its std module
    /// declares it.
    #[must_use]
    pub fn builtin_declaration(&self, builtin: crate::BuiltinType) -> Option<NominalId> {
        KnownDecl::of_builtin(builtin)
            .map(KnownDecl::nominal)
            .or_else(|| {
                self.builtin_declarations
                    .get(&builtin)
                    .copied()
                    .map(NominalId::from_minted_declaration)
            })
    }

    /// The builtin a declaration is, when it is one.
    #[must_use]
    pub fn declared_builtin(&self, declaration: DefId) -> Option<crate::BuiltinType> {
        KnownDecl::of(NominalId::from_minted_declaration(declaration))
            .and_then(|known| known.head().builtin())
            .or_else(|| {
                self.builtin_declarations
                    .iter()
                    .find_map(|(builtin, id)| (*id == declaration).then_some(*builtin))
            })
    }

    /// Bind another occurrence to a declaration the checker has identified
    /// as the same source declaration or extern contract.
    pub(crate) fn bind_redeclaration(
        &mut self,
        occurrence: DeclarationOccurrence,
        established: DefId,
    ) -> DefId {
        if let Some(id) = self.declaration(occurrence) {
            return id;
        }
        self.by_occurrence.insert(occurrence, established);
        established
    }

    /// Mint one body for the trait slot in this exact source impl block.
    pub(crate) fn mint_default_impl_body(
        &mut self,
        implementation: DefId,
        slot: DefId,
        receiver: &ReceiverInstance,
        trait_args: &[crate::Ty],
    ) -> DefId {
        let key = (implementation, slot);
        let method = self.name(slot);
        let declaring_trait = self.owner(slot).expect("a trait owns its method slot");
        if let Some(&established) = self.default_bodies.get(&key) {
            return established;
        }
        let receiver_path = receiver.head.receiver_path(self).to_string();
        let owner = receiver.head.declaration(self).map(NominalId::declaration);
        let name = if owner.is_some() {
            Ident::from_symbol(method)
        } else {
            Ident::from_symbol(Symbol::intern(&format!(
                "{}::{method}",
                receiver.head.spelling()
            )))
        };
        let rendered_receiver = if receiver.args.is_empty() {
            receiver_path.clone()
        } else {
            format!(
                "{receiver_path}<{}>",
                receiver
                    .args
                    .iter()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        };
        let mut applied_trait = self.path(declaring_trait).to_string();
        if !trait_args.is_empty() {
            applied_trait.push('<');
            applied_trait.push_str(
                &trait_args
                    .iter()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>()
                    .join(", "),
            );
            applied_trait.push('>');
        }
        let path = format!(
            "{receiver_path}::<default impl {applied_trait} for {rendered_receiver}>::{method}",
        );
        let id = self.push_in(
            self.module(implementation),
            DefRow {
                name,
                kind: DeclarationKind::DefaultImplMethod,
                module: None,
                owner,
                site: None,
                path,
            },
        );
        self.default_bodies.insert(key, id);
        id
    }

    /// The shared sourceless request protocol for lambda actor calls.
    pub(crate) fn lambda_actor_protocol(&mut self) -> DefId {
        if let Some(established) = self.lambda_actor_protocol {
            return established;
        }
        let path = crate::actor_protocol::LAMBDA_ACTOR_PROTOCOL_PATH;
        let id = self.push_row(DefRow {
            name: Ident::new(path),
            kind: DeclarationKind::RequestProtocol,
            module: None,
            owner: None,
            site: None,
            path: path.to_string(),
        });
        self.lambda_actor_protocol = Some(id);
        id
    }

    /// A synthesized default body has no source module. The impl that
    /// inherited it is the declaration an importer must keep in scope.
    pub(crate) fn impl_provider(&self, method: DefId) -> Option<ModuleId> {
        if self.kind(method) == DeclarationKind::DefaultImplMethod {
            let implementation = self
                .default_bodies
                .iter()
                .find_map(|(&(owner, _), &body)| (body == method).then_some(owner))?;
            self.module(implementation)
        } else {
            self.module(method)
        }
    }

    /// Every trait default body minted for this source impl.
    #[must_use]
    pub fn default_impl_bodies_in(&self, implementation: DefId) -> Vec<DefId> {
        let mut bodies: Vec<DefId> = self
            .default_bodies
            .iter()
            .filter(|((owner, _), _)| *owner == implementation)
            .map(|(_, body)| *body)
            .collect();
        bodies.sort_unstable_by_key(|body| body.0);
        bodies
    }

    /// Every body minted for a trait slot's default, one per impl that
    /// inherits it, in minting order.
    #[must_use]
    pub fn default_impl_bodies_of(&self, slot: DefId) -> Vec<DefId> {
        let mut bodies: Vec<DefId> = self
            .default_bodies
            .iter()
            .filter(|((_, owner_slot), _)| *owner_slot == slot)
            .map(|(_, body)| *body)
            .collect();
        bodies.sort_unstable_by_key(|body| body.0);
        bodies
    }

    /// The body identity the checker minted for this source impl and slot.
    #[must_use]
    pub fn default_impl_body(&self, implementation: DefId, slot: DefId) -> Option<DefId> {
        self.default_bodies.get(&(implementation, slot)).copied()
    }

    /// Resolve an exact source occurrence.
    #[must_use]
    pub fn declaration(&self, occurrence: DeclarationOccurrence) -> Option<DefId> {
        self.by_occurrence
            .get(&occurrence)
            .or_else(|| {
                self.sources
                    .get(&occurrence.module()?)?
                    .by_occurrence
                    .get(&occurrence)
            })
            .copied()
    }

    /// The nominal identity established for a source occurrence.
    #[must_use]
    pub fn nominal(&self, occurrence: DeclarationOccurrence) -> Option<NominalId> {
        self.declaration(occurrence)
            .map(NominalId::from_minted_declaration)
    }

    /// The source occurrence that established a canonical path.
    #[must_use]
    pub(crate) fn occurrence_by_path(&self, canonical_path: &str) -> Option<DeclarationOccurrence> {
        self.lookup_path(canonical_path)
            .and_then(|id| self.site(id))
    }

    /// Resolve a canonical declaration path established by the checker.
    /// This is a name-resolution index into the same authority, not a mint.
    ///
    /// TRANSITION: WHY some callers still resolve declarations by canonical
    /// path. WHEN all callers use `DefId`. WHAT delete `lookup_path` with
    /// `by_path`.
    #[must_use]
    pub fn lookup_path(&self, canonical_path: &str) -> Option<DefId> {
        self.by_path.get(canonical_path).copied().or_else(|| {
            if !canonical_path.starts_with("std.") {
                return None;
            }
            canonical_path.rmatch_indices('.').find_map(|(end, _)| {
                let owner = self.module_for_path(&canonical_path[..end])?;
                self.sources
                    .get(&owner)?
                    .by_path
                    .get(canonical_path)
                    .copied()
            })
        })
    }

    /// The declaration kind established for a canonical path.
    ///
    /// Call resolution needs the kind, not only the identity: `Counter::helper`
    /// and `Counter::bump` are both `{actor}::{leaf}` spellings, and only the
    /// `ActorMethod` one is a callable a sibling handler may name directly.
    #[must_use]
    pub fn declaration_kind_by_path(&self, canonical_path: &str) -> Option<DeclarationKind> {
        self.lookup_path(canonical_path).map(|id| self.kind(id))
    }

    /// Whether this source module already contributed rows for its source
    /// items.
    ///
    /// Registry mirrors can re-parse source that the module graph already
    /// inventoried. They are lookup adapters, not a second source authority;
    /// callers use this predicate to avoid claiming a second set of spans for
    /// the same declarations. A registry-loaded extern declares a row with an
    /// empty span before the module's source is read; it is not a source item
    /// and does not count.
    #[must_use]
    pub(crate) fn module_has_source_declarations(&self, module: ModuleId) -> bool {
        self.defs.iter().any(|row| {
            row.module == Some(module)
                && row
                    .site
                    .is_some_and(|site| site.item_start != site.item_end)
        })
    }

    /// Every source declaration with its establishing occurrence, in mint
    /// order. Read-only: tests and tooling inventory the table with it;
    /// nothing downstream may derive a new identity from the rows.
    pub fn declarations(&self) -> impl Iterator<Item = (DeclarationOccurrence, DefId)> + '_ {
        self.ids()
            .filter_map(|id| self.site(id).map(|site| (site, id)))
    }
}

#[cfg(any(test, feature = "test"))]
thread_local! {
    /// The table hand-built test fixtures mint into; see [`DefId::for_test`].
    static FIXTURE_DEFS: std::cell::RefCell<DefTable> = std::cell::RefCell::new(DefTable::new());
}

#[cfg(any(test, feature = "test"))]
impl DefId {
    /// Mint (or return) a fixture row rendered as `path` in this thread's
    /// fixture table. A fixture module that renders its ids carries
    /// [`DefTable::fixture`].
    #[doc(hidden)]
    pub fn for_test(path: impl AsRef<str>) -> DefId {
        FIXTURE_DEFS.with(|defs| defs.borrow_mut().mint_for_test(path))
    }
}

#[cfg(any(test, feature = "test"))]
impl NominalId {
    #[doc(hidden)]
    pub fn for_test(path: impl AsRef<str>) -> NominalId {
        NominalId::from_minted_declaration(DefId::for_test(path))
    }
}

/// Fixture minting for tests that build IR by hand.
#[cfg(any(test, feature = "test"))]
impl DefTable {
    /// A snapshot of this thread's fixture table, holding every row
    /// [`DefId::for_test`] minted so far.
    #[doc(hidden)]
    #[must_use]
    pub fn fixture() -> std::sync::Arc<DefTable> {
        FIXTURE_DEFS.with(|defs| std::sync::Arc::new(defs.borrow().clone()))
    }

    /// Mint (or return) a sourceless row rendered as `path`.
    #[doc(hidden)]
    pub fn mint_for_test(&mut self, path: impl AsRef<str>) -> DefId {
        let path = path.as_ref();
        if let Some(&established) = self.by_path.get(path) {
            return established;
        }
        let id = self.push_row(DefRow {
            name: Ident::new(path),
            kind: DeclarationKind::Function,
            module: None,
            owner: None,
            site: None,
            path: path.to_string(),
        });
        self.by_path.insert(path.to_string(), id);
        id
    }

    #[doc(hidden)]
    pub fn mint_nominal_for_test(&mut self, path: impl AsRef<str>) -> NominalId {
        NominalId::from_minted_declaration(self.mint_for_test(path))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn display_renders_from_owner_chain_without_stored_display_path() {
        let mut table = DefTable::new();
        let module = table.mint_module("pkg.mod", &[PathBuf::from("/nonexistent/pkg/mod.hew")]);
        let trait_occ =
            DeclarationOccurrence::new(Some(module), &(0..10), DeclarationKind::Trait, 0);
        let trait_id = table
            .declare(trait_occ, Ident::new("Order"), None, "pkg.mod.Order")
            .unwrap();
        let event_occ = DeclarationOccurrence::new(
            Some(module),
            &(12..20),
            DeclarationKind::MachineEventType,
            0,
        );
        let event = table
            .declare(
                event_occ,
                Ident::new("Event"),
                Some(trait_id),
                "pkg.mod.Order.Event",
            )
            .unwrap();
        let method_occ =
            DeclarationOccurrence::new(Some(module), &(22..30), DeclarationKind::TraitMethod, 0);
        let method = table
            .declare(
                method_occ,
                Ident::new("run"),
                Some(trait_id),
                "pkg.mod.Order::run",
            )
            .unwrap();
        let impl_occ =
            DeclarationOccurrence::new(Some(module), &(32..39), DeclarationKind::ImplBlock, 0);
        let implementation = table
            .declare(impl_occ, Ident::new("impl"), None, "pkg.mod.example_impl")
            .unwrap();
        let builtin_default = table.mint_default_impl_body(
            implementation,
            method,
            &crate::ReceiverInstance {
                head: crate::TypeHead::Builtin(crate::BuiltinType::I64).into(),
                args: Vec::new(),
            },
            &[],
        );

        assert_eq!(table.display(trait_id), "Order");
        assert_eq!(table.display(event), "Order.Event");
        assert_eq!(table.display(method), "Order::run");
        assert_eq!(table.display(builtin_default), "i64::run");
    }

    #[test]
    fn same_source_root_and_module_intern_one_identity() {
        let mut table = DefTable::new();
        let source = PathBuf::from("/nonexistent/oracle_mod.hew");
        let module = table.mint_module("oracle_mod", std::slice::from_ref(&source));
        let root = table
            .mint_root_module(std::slice::from_ref(&source))
            .expect("root with a source mints an identity");
        assert_eq!(module, root, "one source = one identity, however reached");
        assert_eq!(table.module_path(root), "oracle_mod");
    }

    #[test]
    fn source_lookup_preserves_aliases_and_distinct_module_owners() {
        let std = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std");
        let option_source = std.join("option.hew");
        let option_canonical = option_source.canonicalize().unwrap();
        let option_alias = std.join("net/../option.hew");
        let result_source = std.join("result.hew");
        let mut table = DefTable::new();
        let option = table.mint_module("std.option", &[option_source]);
        let result = table.mint_module("std.result", std::slice::from_ref(&result_source));

        assert_eq!(table.module_for_source(&option_canonical), Some(option));
        assert_eq!(table.module_for_source(&option_alias), Some(option));
        assert_eq!(table.module_for_source(&result_source), Some(result));
        assert_ne!(option, result);
        assert_eq!(
            table.mint_root_module(std::slice::from_ref(&option_alias)),
            Some(option),
            "an alias of the imported source retains its identity as a root"
        );
        assert_eq!(
            table.module_for_source(&std.join("unknown-source.hew")),
            None
        );
    }

    #[test]
    fn peer_file_mints_one_identity_across_assembly_routes() {
        let mut table = DefTable::new();
        let pkg_hew = PathBuf::from("/nonexistent/pkg/pkg.hew");
        let aaa_hew = PathBuf::from("/nonexistent/pkg/aaa.hew");
        table.mint_module("pkg", &[pkg_hew.clone(), aaa_hew.clone()]);
        let as_peer = table.mint_source_file_module("pkg", &aaa_hew);
        let as_module = table.mint_module("pkg.aaa", std::slice::from_ref(&aaa_hew));
        assert_eq!(as_peer, as_module, "one file = one identity, either route");
        assert_eq!(table.module_path(as_peer), "pkg.aaa");
        assert_eq!(table.module_path_for_source(&pkg_hew), Some("pkg"));
        assert_eq!(table.module_path_for_source(&aaa_hew), Some("pkg.aaa"));
    }

    #[test]
    fn source_file_render_colliding_with_distinct_module_is_disambiguated() {
        let mut table = DefTable::new();
        table.mint_module("pkg.aaa", &[PathBuf::from("/elsewhere/aaa.hew")]);
        let peer = table.mint_source_file_module("pkg", &PathBuf::from("/nonexistent/pkg/aaa.hew"));
        assert_eq!(
            table.module_path(peer),
            "pkg.aaa#file",
            "distinct sources must never merge under one render"
        );
    }

    /// Three distinct files whose stems sanitize to ONE render must mint
    /// three DISTINCT identities. A single-application disambiguator
    /// re-derives the same suffixed string for the third file and silently
    /// overwrites the second's `by_path` slot — a false merge on the very
    /// axis this table exists to make injective.
    #[test]
    fn repeated_render_collisions_mint_distinct_identities() {
        let mut table = DefTable::new();
        let a = table.mint_source_file_module("pkg", &PathBuf::from("/nonexistent/pkg/a-b.hew"));
        let b = table.mint_source_file_module("pkg", &PathBuf::from("/nonexistent/pkg/a+b.hew"));
        let c = table.mint_source_file_module("pkg", &PathBuf::from("/nonexistent/pkg/a.b.hew"));
        assert_ne!(a, b);
        assert_ne!(b, c);
        assert_ne!(a, c);
        let renders = [
            table.module_path(a).to_string(),
            table.module_path(b).to_string(),
            table.module_path(c).to_string(),
        ];
        let unique: rustc_hash::FxHashSet<&String> = renders.iter().collect();
        assert_eq!(
            unique.len(),
            3,
            "every colliding file must keep its own render, got {renders:?}"
        );
        for (id, render) in [(a, &renders[0]), (b, &renders[1]), (c, &renders[2])] {
            assert_eq!(
                table.module_path(id),
                render,
                "render lookup must stay stable after later mints"
            );
        }
    }

    /// Two distinct sources reaching `mint_module` under one canonical path
    /// must mint two identities. Returning the established one would equate
    /// the declarations of two files, which is the merge this table exists to
    /// prevent.
    #[test]
    fn module_render_colliding_with_distinct_source_is_disambiguated() {
        let mut table = DefTable::new();
        let first = table.mint_module("lib", &[PathBuf::from("/one/lib.hew")]);
        let second = table.mint_module("lib", &[PathBuf::from("/two/lib.hew")]);
        assert_ne!(first, second, "distinct sources must never merge");
        assert_eq!(table.module_path(first), "lib");
        assert_eq!(table.module_path(second), "lib#mod");
        assert_eq!(
            table.module_path_for_source(Path::new("/one/lib.hew")),
            Some("lib")
        );
        assert_eq!(
            table.module_path_for_source(Path::new("/two/lib.hew")),
            Some("lib#mod")
        );
    }

    #[test]
    fn embedded_source_dot_spelling_reuses_module_identity() {
        let mut table = DefTable::new();
        let first = table.mint_module(
            "virtual.failure",
            &[PathBuf::from("virtual-missing/failure.hew")],
        );
        let second = table.mint_module(
            "virtual.failure",
            &[PathBuf::from("./virtual-missing/failure.hew")],
        );
        assert_eq!(first, second);
        assert_eq!(table.module_path(second), "virtual.failure");
    }

    /// A sourceless mint (`std.builtins`) is a placeholder for the module, not
    /// a competing identity: the first source to claim that path adopts it.
    #[test]
    fn sourceless_module_render_is_adopted_by_its_first_source() {
        let mut table = DefTable::new();
        let placeholder = table.mint_module("std.builtins", &[]);
        let sourced = table.mint_module("std.builtins", &[PathBuf::from("/std/builtins.hew")]);
        assert_eq!(placeholder, sourced, "one module, one identity");
        assert_eq!(table.module_path(sourced), "std.builtins");
        assert_eq!(
            table.module_path_for_source(Path::new("/std/builtins.hew")),
            Some("std.builtins")
        );
    }

    #[test]
    fn root_stem_colliding_with_distinct_module_path_is_disambiguated() {
        let mut table = DefTable::new();
        table.mint_module("util", &[PathBuf::from("/imported/util.hew")]);
        let root = table
            .mint_root_module(&[PathBuf::from("/elsewhere/util.hew")])
            .expect("root mints");
        assert_eq!(
            table.module_path(root),
            "util#root",
            "distinct sources must not merge string-keyed namespaces"
        );
    }

    #[test]
    fn sourceless_root_has_occurrence_identity_but_keeps_bare_namespace() {
        let mut table = DefTable::new();
        assert_eq!(table.mint_root_module(&[]), None);
        assert_eq!(table.mint_synthetic_root(), table.root_module().unwrap());
        assert_eq!(table.root_module_path(), None);
    }

    #[test]
    fn declaration_routes_converge_on_source_occurrence() {
        let mut table = DefTable::new();
        let source = PathBuf::from("/nonexistent/pkg/worker.hew");
        let imported = table.mint_module("pkg.worker", std::slice::from_ref(&source));
        let rooted = table
            .mint_root_module(std::slice::from_ref(&source))
            .expect("source-backed root");
        assert_eq!(imported, rooted);
        let occurrence =
            DeclarationOccurrence::new(Some(imported), &(10..40), DeclarationKind::Function, 0);
        let first = table
            .declare(
                occurrence,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "pkg.worker.run",
            )
            .expect("first claim");
        let second = table
            .declare(
                occurrence,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "pkg.worker.run",
            )
            .expect("same route-independent claim");
        assert_eq!(first, second);
        assert_eq!(table.declaration(occurrence), Some(first));
    }

    #[test]
    fn same_leaf_in_different_modules_has_distinct_identity() {
        let mut table = DefTable::new();
        let left = table.mint_module("left", &[PathBuf::from("/nonexistent/left.hew")]);
        let right = table.mint_module("right", &[PathBuf::from("/nonexistent/right.hew")]);
        let left_occurrence =
            DeclarationOccurrence::new(Some(left), &(0..8), DeclarationKind::Type, 0);
        let right_occurrence =
            DeclarationOccurrence::new(Some(right), &(0..8), DeclarationKind::Type, 0);
        let left_id = table
            .declare(
                left_occurrence,
                Ident::from_symbol(Symbol::intern("Item")),
                None,
                "left.Item",
            )
            .unwrap();
        let right_id = table
            .declare(
                right_occurrence,
                Ident::from_symbol(Symbol::intern("Item")),
                None,
                "right.Item",
            )
            .unwrap();
        assert_ne!(left_id, right_id);
    }

    #[test]
    fn a_second_path_for_one_occurrence_is_refused_naming_both_spellings() {
        let mut table = DefTable::new();
        let module = table.mint_module("m", &[PathBuf::from("/nonexistent/m.hew")]);
        let occurrence =
            DeclarationOccurrence::new(Some(module), &(0..8), DeclarationKind::Function, 0);
        let established = table
            .declare(
                occurrence,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "m.run",
            )
            .unwrap();
        // Repeating the established claim is idempotent.
        assert_eq!(
            table
                .declare(
                    occurrence,
                    Ident::from_symbol(Symbol::intern("run")),
                    None,
                    "m.run"
                )
                .unwrap(),
            established
        );
        let error = table
            .declare(
                occurrence,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "pkg.m.run",
            )
            .expect_err("one declaration has one render");
        let message = error.to_string();
        assert!(
            message.contains("`m.run`") && message.contains("`pkg.m.run`"),
            "{message}"
        );
        assert_eq!(table.lookup_path("m.run"), Some(established));
        assert_eq!(table.lookup_path("pkg.m.run"), None);
    }

    #[test]
    fn two_declarations_claiming_one_path_fail_closed() {
        let mut table = DefTable::new();
        let module = table.mint_module("m", &[PathBuf::from("/nonexistent/m.hew")]);
        let first = DeclarationOccurrence::new(Some(module), &(0..8), DeclarationKind::Function, 0);
        let second =
            DeclarationOccurrence::new(Some(module), &(9..17), DeclarationKind::Function, 0);
        table
            .declare(
                first,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "m.run",
            )
            .unwrap();
        assert!(matches!(
            table.declare(
                second,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "m.run"
            ),
            Err(DeclarationIdentityError::PathAlreadyDeclared { .. })
        ));
        assert!(table.declaration(second).is_none());
        // A second occurrence must not be able to steal a spelling either.
        let mut table = DefTable::new();
        let module = table.mint_module("m", &[PathBuf::from("/nonexistent/m.hew")]);
        let first = DeclarationOccurrence::new(Some(module), &(0..8), DeclarationKind::Function, 0);
        let second =
            DeclarationOccurrence::new(Some(module), &(9..17), DeclarationKind::Function, 0);
        let first_id = table
            .declare(
                first,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "m.run",
            )
            .unwrap();
        table
            .declare(
                second,
                Ident::from_symbol(Symbol::intern("stop")),
                None,
                "m.stop",
            )
            .unwrap();
        assert!(table
            .declare(
                second,
                Ident::from_symbol(Symbol::intern("run")),
                None,
                "m.run"
            )
            .is_err());
        assert_eq!(table.lookup_path("m.run"), Some(first_id));
        assert_eq!(table.declaration(first), Some(first_id));
    }
}
