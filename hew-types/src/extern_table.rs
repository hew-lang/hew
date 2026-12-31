//! Single-owner extern contract table.
//!
//! One C symbol resolves under exactly ONE contract per compile. The table is
//! the checker's single authority for extern symbol identity: every
//! `extern "C"` declaration either MINTS its symbol's contract (first
//! declaration wins) or must resolve to the established contract through the
//! canonicalized structural signature compare — the compare ALWAYS runs, for
//! every further declaration of an established symbol; there is no
//! same-declaration-site shortcut, because a byte-offset span carries no
//! file identity and peer files of one directory module can align spans
//! exactly. A declaration that disagrees is a conflict at the declaration
//! site, program-wide — visibility does not partition ABI identity, the
//! linker sees one symbol.
//!
//! Provenance stays PER DECLARATION. The contract owns the symbol's ABI;
//! each declaration record keeps its own declaring module and endpoint, and
//! call-site facts (call authority, `trusted_compiled_stdlib`, lifecycle
//! authorization) derive from the declaration used at the call site — never
//! from whichever declaration happened to mint the symbol. A user
//! re-declaration of a stdlib symbol therefore adopts the ABI contract
//! without inheriting stdlib provenance, and registration order cannot
//! change a call's authority.
//!
//! The table also carries the extern-declaration index that gates `unsafe`:
//! a call requires `unsafe` exactly when its resolved declaration key names
//! an extern declaration recorded here. Every declaration registers —
//! including one whose signature CONFLICTS with the established contract
//! (registration first, diagnosis second): the conflict is a hard error, but
//! the declaration must not fall out of the unsafe/extern indexes while the
//! rest of the program is checked.
//!
//! Two extern surfaces have no comparable ABI contract: registry-backed
//! stdlib imports, whose signature metadata is a presentation surface rather
//! than a source contract, and the codegen-intercepted layout witnesses
//! (`hew_channel_*_layout`), whose declared signatures are arity placeholders
//! for the stdlib impl bodies. Both are still calls across the FFI boundary,
//! so both are recorded here with a checker-minted declaration and a `None`
//! contract; the `unsafe` gate reads one index either way. Neither owns a
//! call endpoint: a mirror row publishes the key it was registered under,
//! not a linkable symbol, so call-target resolution reads endpoint-owning
//! rows only and leaves the witness calls to their runtime families.

use rustc_hash::FxHashMap as HashMap;

use hew_parser::ast::Span;

use crate::ty::Ty;
use crate::DefId;

/// Index of a contract in its owning [`ExternTable`]; meaningless across
/// tables.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ExternContractId(u32);

/// The single ABI contract of one C symbol.
///
/// `owner` is the fn-sig declaration identity of the declaration that MINTED
/// the contract (the first declaration in registration order). Later
/// agreeing declarations of the same symbol adopt this contract; their own
/// provenance stays on their [`ExternDeclaration`] records.
#[derive(Debug, Clone)]
pub struct ExternContract {
    pub owner: DefId,
    /// Monomorphic C symbol.
    pub symbol: String,
    /// Registered parameter types and ownership, resolved in the minting
    /// declaration's lexical context. Adoption requires exact equality of
    /// both type identities and argument ownership.
    pub params: Vec<crate::CallableParameter<Ty>>,
    pub return_type: Ty,
    pub is_variadic: bool,
    /// Minting declaration's span, for conflict diagnostics.
    pub span: Span,
    pub declaring_module: Option<String>,
    /// Minting declaration's own source file, when its module recorded
    /// per-item attribution. Item spans carry no file
    /// identity, so this is what lets a conflict note name the actual peer
    /// file of a directory module instead of the module's primary file.
    pub declaring_source: Option<std::path::PathBuf>,
}

/// One extern declaration's own record — the provenance unit.
#[derive(Debug, Clone)]
pub struct ExternDeclaration {
    /// The established contract this declaration resolved to. `None` for a
    /// template declaration (no call-independent symbol) and for a
    /// declaration whose signature conflicted with the established contract
    /// (registered for `unsafe`/call-target indexing; the conflict is a
    /// separate hard error).
    pub contract: Option<ExternContractId>,
    /// This declaration's own endpoint. Empty for template declarations.
    pub symbol: String,
    /// This declaration's own declaring module — the authority for
    /// call-site provenance (`trusted_compiled_stdlib`, lifecycle joins).
    pub declaring_module: Option<String>,
    /// Whether this declaration owns the call endpoint for its key.
    ///
    /// A source `extern` declaration does, including a conflicting or
    /// template one: the linker binds its calls to the symbol it names. A
    /// contract-less MIRROR row (registry presentation metadata, the
    /// codegen-intercepted layout witnesses) does not — it exists to gate
    /// `unsafe` and to carry provenance, while the call's executable
    /// identity comes from the runtime catalog. Call-target resolution
    /// reads only endpoint-owning rows; the `unsafe` gate reads both.
    pub owns_endpoint: bool,
}

/// The checked job contract. Only a resource job can carry an interrupt.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OffloadKind {
    Shared,
    BlockingOn {
        parameter: usize,
        interrupt: Option<(DefId, String)>,
    },
}

impl OffloadKind {
    #[must_use]
    pub fn borrows(&self, index: usize) -> bool {
        matches!(self, Self::BlockingOn { parameter, .. } if *parameter == index)
    }
}

/// Per-compile single-owner extern authority. One instance per
/// `check_program` run; published in `TypeCheckOutput`.
#[derive(Debug, Clone, Default)]
pub struct ExternTable {
    contracts: Vec<ExternContract>,
    by_symbol: HashMap<String, ExternContractId>,
    /// Every source extern declaration, keyed by its fn-sig declaration
    /// identity.
    declarations: HashMap<DefId, ExternDeclaration>,
    /// First declaration of `(symbol, declaring module)` — the
    /// opaque-handle method resolution probe (mirrors the legacy
    /// first-match scan over source declarations).
    by_symbol_and_module: HashMap<(String, Option<String>), DefId>,
    /// Declarations marked `#[offload]`: a call parks its task and runs the
    /// C function on the blocking pool. Per declaration, like provenance.
    offloaded: HashMap<DefId, OffloadKind>,
    /// Runtime families selected and validated at their canonical source
    /// declarations. An invalid declaration stays in the index so normal
    /// call resolution cannot turn it into a blocking FFI call.
    runtime_families: HashMap<DefId, Result<crate::RuntimeCallFamily, ()>>,
    /// Source methods whose checked declaration uses the actor ingress ABI.
    actor_ingress: HashMap<DefId, &'static crate::runtime_call::DeclaredRuntimeMethod>,
}

impl ExternTable {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// The established contract for a C symbol, if one was minted.
    #[must_use]
    pub fn established(&self, symbol: &str) -> Option<(ExternContractId, &ExternContract)> {
        let id = *self.by_symbol.get(symbol)?;
        Some((id, &self.contracts[id.0 as usize]))
    }

    /// Mint the contract for a declaration. First declaration of a symbol
    /// wins; minting a symbol that already has a contract is a caller bug
    /// (resolve through [`Self::established`] first).
    ///
    /// # Panics
    ///
    /// Panics when the symbol already has a contract (a silent second mint
    /// would orphan the first contract), when the symbol is empty (template
    /// declarations have no symbol-owned contract — register them with
    /// [`Self::register_detached_declaration`]), or when more than
    /// `u32::MAX` contracts are minted in one compile.
    pub(crate) fn mint(&mut self, contract: ExternContract) -> ExternContractId {
        assert!(
            !contract.symbol.is_empty(),
            "a symbol-less declaration cannot own a symbol contract"
        );
        let id = ExternContractId(
            u32::try_from(self.contracts.len()).expect("more than u32::MAX extern contracts"),
        );
        let previous = self.by_symbol.insert(contract.symbol.clone(), id);
        assert!(
            previous.is_none(),
            "extern contract for `{}` minted twice",
            contract.symbol
        );
        self.record_declaration(
            contract.owner,
            ExternDeclaration {
                contract: Some(id),
                symbol: contract.symbol.clone(),
                declaring_module: contract.declaring_module.clone(),
                owns_endpoint: true,
            },
        );
        self.contracts.push(contract);
        id
    }

    /// Record a further declaration that resolved (by signature agreement)
    /// to an established contract. The declaration keeps its OWN provenance;
    /// only the ABI contract is shared.
    pub(crate) fn adopt_declaration(
        &mut self,
        declaration: DefId,
        symbol: String,
        declaring_module: Option<String>,
        id: ExternContractId,
    ) {
        self.record_declaration(
            declaration,
            ExternDeclaration {
                contract: Some(id),
                symbol,
                declaring_module,
                owns_endpoint: true,
            },
        );
    }

    /// Record a source extern declaration that carries no contract slot: a
    /// template declaration (empty `symbol`), or a declaration whose
    /// signature CONFLICTED with the established contract. Registration is
    /// unconditional so the declaration keeps its `unsafe` gate and its
    /// call-target endpoint while the conflict error propagates.
    pub(crate) fn register_detached_declaration(
        &mut self,
        declaration: DefId,
        symbol: String,
        declaring_module: Option<String>,
    ) {
        self.record_declaration(
            declaration,
            ExternDeclaration {
                contract: None,
                symbol,
                declaring_module,
                owns_endpoint: true,
            },
        );
    }

    /// Record an extern declaration that has no comparable ABI contract.
    ///
    /// Registry metadata mirrors a shipped module's extern surface, and the
    /// codegen-intercepted channel layout witnesses declare arity placeholders
    /// whose real out-parameter ABI is emitted by codegen. Neither is a source
    /// declaration: the function keeps its `unsafe` gate and provenance but
    /// does not join the source-provenance probe (`by_symbol_and_module`) that
    /// opaque-handle resolution walks, and it does not own a call endpoint —
    /// a witness call is executed by its runtime family, not by a link to the
    /// key the mirror publishes.
    pub(crate) fn register_contractless_declaration(
        &mut self,
        declaration: DefId,
        symbol: String,
        declaring_module: Option<String>,
    ) {
        self.declarations.insert(
            declaration,
            ExternDeclaration {
                contract: None,
                symbol,
                declaring_module,
                owns_endpoint: false,
            },
        );
    }

    fn record_declaration(&mut self, declaration: DefId, record: ExternDeclaration) {
        if !record.symbol.is_empty() {
            self.by_symbol_and_module
                .entry((record.symbol.clone(), record.declaring_module.clone()))
                .or_insert_with(|| declaration);
        }
        self.declarations.insert(declaration, record);
    }

    /// Record the checked binding, returning true for its first refusal.
    /// A later visit cannot repair a declaration whose ABI was rejected.
    pub(crate) fn bind_runtime_family(
        &mut self,
        declaration: DefId,
        family: Result<crate::RuntimeCallFamily, ()>,
    ) -> bool {
        if matches!(self.runtime_families.get(&declaration), Some(Err(()))) {
            return false;
        }
        self.runtime_families.insert(declaration, family);
        family.is_err()
    }

    #[must_use]
    pub(crate) fn runtime_family(
        &self,
        declaration: DefId,
    ) -> Option<Result<crate::RuntimeCallFamily, ()>> {
        self.runtime_families.get(&declaration).copied()
    }

    pub(crate) fn bind_actor_ingress(
        &mut self,
        declaration: DefId,
        contract: &'static crate::runtime_call::DeclaredRuntimeMethod,
    ) {
        self.actor_ingress.insert(declaration, contract);
    }

    pub(crate) fn actor_ingress(
        &self,
        declaration: DefId,
    ) -> Option<&'static crate::runtime_call::DeclaredRuntimeMethod> {
        self.actor_ingress.get(&declaration).copied()
    }

    /// Mark a validated `#[offload]` declaration.
    pub(crate) fn mark_offload(&mut self, declaration: DefId, kind: OffloadKind) {
        self.offloaded.insert(declaration, kind);
    }

    #[must_use]
    pub fn offload(&self, declaration: DefId) -> Option<&OffloadKind> {
        self.offloaded.get(&declaration)
    }

    /// Only a checked hook may borrow its job's opaque resource directly.
    pub(crate) fn is_interrupt(&self, declaration: DefId) -> bool {
        self.offloaded.values().any(|kind| {
            matches!(kind,
                OffloadKind::BlockingOn { interrupt: Some((id, _)), .. } if *id == declaration)
        })
    }

    /// The Hew call outcome, shared by a direct call and its function value.
    #[must_use]
    pub fn call_result(&self, declaration: DefId, result: Ty) -> Ty {
        if self.is_offload(declaration) {
            Ty::result(
                result,
                Ty::Named {
                    head: crate::KnownDecl::OffloadError.head(),
                    args: vec![],
                },
            )
        } else {
            result
        }
    }

    /// Whether a call through `declaration` parks its task while the C
    /// function runs on the blocking pool.
    #[must_use]
    pub fn is_offload(&self, declaration: DefId) -> bool {
        self.offloaded.contains_key(&declaration)
    }

    /// Whether `declaration` names a registered extern declaration — the
    /// `unsafe`-gating authority.
    #[must_use]
    pub fn requires_unsafe(&self, declaration: DefId) -> bool {
        self.declarations.contains_key(&declaration)
    }

    /// The declaration record for a fn-sig declaration key — the call-site
    /// provenance authority.
    ///
    /// Only endpoint-owning declarations answer here. A contract-less mirror
    /// row would otherwise publish its own key as the call's endpoint and
    /// displace the runtime-family classification the witness calls need.
    #[must_use]
    pub fn declaration(&self, declaration: DefId) -> Option<&ExternDeclaration> {
        self.declarations
            .get(&declaration)
            .filter(|record| record.owns_endpoint)
    }

    /// The contract a declaration key resolves to, when it is a
    /// contract-bearing extern declaration.
    #[must_use]
    pub fn contract_for_declaration(&self, declaration: DefId) -> Option<&ExternContract> {
        let id = self.declarations.get(&declaration)?.contract?;
        Some(&self.contracts[id.0 as usize])
    }

    /// The first declaration of `symbol` declared by exactly `module`, with
    /// its record — the module-authority probe behind opaque-handle method
    /// resolution.
    #[must_use]
    pub fn declaration_by_symbol_and_module(
        &self,
        symbol: &str,
        module: &str,
    ) -> Option<(&DefId, &ExternDeclaration)> {
        let key = self
            .by_symbol_and_module
            .get(&(symbol.to_string(), Some(module.to_string())))?;
        Some((key, &self.declarations[key]))
    }
}
