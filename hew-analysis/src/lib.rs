//! Shared analysis library for Hew language tooling.
//!
//! This crate provides LSP-independent analysis logic that can be shared between
//! `hew-lsp` (native LSP server) and `hew-wasm` (browser-based editor support).
//! All result types use plain offsets and strings rather than LSP protocol types.

mod ast_visit;
pub mod calls;
pub mod code_actions;
pub mod completions;
pub mod definition;
mod describe;
pub mod editor;
pub mod expansion;
mod expected;
pub mod folding;
pub mod hover;
pub mod identity;
pub mod inlay_hints;
pub mod machine_scope;
mod method_lookup;
pub mod references;
pub mod rename;
pub mod selection;
pub mod semantic_tokens;
pub mod signature_help;
pub mod symbols;
pub mod test_discovery;
pub mod util;

pub use describe::provided_method_signature;

use serde::{Deserialize, Serialize};

// ── Span ─────────────────────────────────────────────────────────────

pub use hew_parser::diagnostic::{DiagnosticFix as CodeAction, OffsetSpan, TextEdit as RenameEdit};

// ── Hover ────────────────────────────────────────────────────────────

/// Result of a hover request.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HoverResult {
    pub contents: String,
    pub span: Option<OffsetSpan>,
}

// ── Completions ──────────────────────────────────────────────────────

/// A single completion suggestion.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompletionItem {
    pub label: String,
    pub kind: CompletionKind,
    pub detail: Option<String>,
    /// Markdown documentation extracted from the doc-comment on the declaration,
    /// if any. Surfaced as `CompletionItem.documentation` in the LSP response.
    pub documentation: Option<String>,
    pub insert_text: Option<String>,
    pub insert_text_is_snippet: bool,
    pub sort_text: Option<String>,
}

/// The kind of a completion item.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CompletionKind {
    Function,
    Variable,
    Keyword,
    Snippet,
    Type,
    Actor,
    Constant,
    Field,
    Method,
    Module,
}

// ── Document symbols ─────────────────────────────────────────────────

/// Information about a symbol in the document.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SymbolInfo {
    pub name: String,
    pub kind: SymbolKind,
    pub span: OffsetSpan,
    pub selection_span: OffsetSpan,
    pub children: Vec<SymbolInfo>,
}

/// The kind of a document symbol.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SymbolKind {
    Function,
    Actor,
    Supervisor,
    Machine,
    Trait,
    Type,
    Constant,
    Wire,
    TypeAlias,
    Impl,
    Field,
    Method,
    State,
    Event,
    Enum,
    Variant,
    Module,
    Constructor,
}

// ── Semantic tokens ──────────────────────────────────────────────────

/// A single semantic token expressed in absolute byte offsets.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct SemanticToken {
    pub start: usize,
    pub length: usize,
    pub token_type: u32,
    pub modifiers: u32,
}

/// Semantic token type indices.
///
/// [`token_types::LEGEND`] is the single authoritative legend order shared with
/// editor integrations such as `hew-lsp`.
pub mod token_types {
    pub const KEYWORD: u32 = 0;
    pub const TYPE: u32 = 1;
    pub const FUNCTION: u32 = 2;
    pub const VARIABLE: u32 = 3;
    pub const NUMBER: u32 = 4;
    pub const STRING: u32 = 5;
    pub const OPERATOR: u32 = 6;
    pub const COMMENT: u32 = 7;
    pub const NAMESPACE: u32 = 8;
    pub const PROPERTY: u32 = 9;
    pub const ENUM_MEMBER: u32 = 10;
    pub const METHOD: u32 = 11;
    pub const PARAMETER: u32 = 12;
    pub const TYPE_PARAMETER: u32 = 13;

    /// Canonical LSP semantic-token type names indexed by the constants above.
    pub const LEGEND: &[&str] = &[
        "keyword",
        "type",
        "function",
        "variable",
        "number",
        "string",
        "operator",
        "comment",
        "namespace",
        "property",
        "enumMember",
        "method",
        "parameter",
        "typeParameter",
    ];

    /// The kind among the first eight that covers `kind`, for the consumers of
    /// `hew-wasm` that know no others. `called` says that `(` follows.
    #[must_use]
    pub const fn basic(kind: u32, called: bool) -> u32 {
        match kind {
            METHOD => FUNCTION,
            PROPERTY | ENUM_MEMBER if called => FUNCTION,
            NAMESPACE | PROPERTY | ENUM_MEMBER | PARAMETER => VARIABLE,
            TYPE_PARAMETER => TYPE,
            _ => kind,
        }
    }
}

/// Semantic token modifier bit flags.
///
/// [`token_modifiers::LEGEND`] is the single authoritative bit-position legend
/// order shared with editor integrations such as `hew-lsp`.
pub mod token_modifiers {
    pub const DECLARATION: u32 = 1 << 0;
    pub const READONLY: u32 = 1 << 1;

    /// Canonical LSP semantic-token modifier names indexed by bit position
    /// (`1 << index`).
    pub const LEGEND: &[&str] = &["declaration", "readonly"];
}

const _: () = {
    assert!(token_types::LEGEND.len() == 14);
    assert!(token_types::KEYWORD == 0);
    assert!(token_types::TYPE == 1);
    assert!(token_types::FUNCTION == 2);
    assert!(token_types::VARIABLE == 3);
    assert!(token_types::NUMBER == 4);
    assert!(token_types::STRING == 5);
    assert!(token_types::OPERATOR == 6);
    assert!(token_types::COMMENT == 7);
    assert!(token_types::NAMESPACE == 8);
    assert!(token_types::PROPERTY == 9);
    assert!(token_types::ENUM_MEMBER == 10);
    assert!(token_types::METHOD == 11);
    assert!(token_types::PARAMETER == 12);
    assert!(token_types::TYPE_PARAMETER == 13);

    assert!(token_modifiers::LEGEND.len() == 2);
    assert!(token_modifiers::DECLARATION == 1 << 0);
    assert!(token_modifiers::READONLY == 1 << 1);
};

// ── Rename ───────────────────────────────────────────────────────────

/// A rename conflict: applying the rename would introduce a name clash.
///
/// `existing_span` points to the pre-existing binding with the requested
/// name (i.e. the `new_name`'s current definition). `offending_span` is
/// the rename site whose new name would collide with it. `message` is a
/// user-facing description suitable for a preview / `showMessage`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RenameConflict {
    pub kind: RenameConflictKind,
    pub existing_span: OffsetSpan,
    pub offending_span: OffsetSpan,
    pub message: String,
}

/// Classification of a rename conflict so consumers can decide how to
/// render it (preview, reject outright, offer force-override, ...).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RenameConflictKind {
    /// The new name already refers to a local binding / parameter in
    /// the same scope.
    ShadowsLocal,
    /// The new name already refers to a top-level item (function, type,
    /// const, actor, wire, ...) in the same file.
    ShadowsTopLevel,
    /// The new name is already brought into scope by an `import`.
    ShadowsImport,
    /// The new name already belongs to another field of this type.
    ShadowsField,
    /// The new name is already a method of the actor around a rename site.
    ShadowsMethod,
}

/// Failure modes for a rename request. Returned by
/// [`rename::plan_rename`](crate::rename::plan_rename) when the rename
/// must be refused before any edit is produced.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
#[non_exhaustive]
pub enum RenameError {
    /// The new name is a language keyword that cannot be used as an identifier.
    Builtin { name: String, message: String },
    /// The new name is syntactically invalid (empty, starts with a
    /// digit, contains non-identifier characters).
    InvalidIdentifier { name: String, message: String },
    /// Applying the rename would introduce one or more name clashes.
    Conflicts { conflicts: Vec<RenameConflict> },
    /// The disk scan encountered an I/O error that prevents a complete
    /// conflict or edit check.  `path` is the file or directory that
    /// could not be read; `message` is the OS error string.
    Io { path: String, message: String },
}

impl From<(std::path::PathBuf, std::io::Error)> for RenameError {
    /// Converts a `(path, io_error)` pair into `RenameError::Io`.
    ///
    /// Used by `for_each_hew_file` to propagate traversal-level I/O errors
    /// (e.g. `symlink_metadata` or `read_dir` failing on a specific path)
    /// with the path that triggered the error included in the result, so the
    /// user-facing message reads "rename failed: /some/path: permission denied"
    /// rather than "rename failed: : permission denied".
    fn from((path, e): (std::path::PathBuf, std::io::Error)) -> Self {
        RenameError::Io {
            path: path.display().to_string(),
            message: e.to_string(),
        }
    }
}

// ── Folding ──────────────────────────────────────────────────────────

/// A foldable range expressed in line numbers (0-based).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct FoldingRange {
    pub start_line: u32,
    pub end_line: u32,
    pub kind: FoldingKind,
}

/// The kind of a folding range.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum FoldingKind {
    Region,
    Imports,
    Comment,
}

// ── Inlay hints ──────────────────────────────────────────────────────

/// An inlay hint displayed inline in the editor.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InlayHint {
    pub offset: usize,
    pub label: String,
    pub kind: InlayHintKind,
    pub padding_left: bool,
}

/// The kind of an inlay hint.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum InlayHintKind {
    Type,
    Parameter,
}

// ── Signature help ───────────────────────────────────────────────────

/// Result of a signature help request.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SignatureHelpResult {
    pub signatures: Vec<SignatureInfo>,
    pub active_signature: Option<u32>,
    pub active_parameter: Option<u32>,
}

/// Information about a single function signature.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SignatureInfo {
    pub label: String,
    /// Markdown documentation extracted from the doc-comment on the declaration,
    /// if any. Surfaced as `SignatureInformation.documentation` in the LSP response.
    pub documentation: Option<String>,
    pub parameters: Vec<ParameterInfo>,
}

/// Label offsets for a single parameter within a signature label.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct ParameterInfo {
    pub label_start: u32,
    pub label_end: u32,
}

/// Whether a declaration may be named from the active editor buffer.
pub(crate) fn visible_from_root(
    tc: &hew_types::TypeCheckOutput,
    declaration: hew_types::DefId,
) -> bool {
    let owner = tc.defs.module(declaration);
    owner.is_none()
        || tc.defs.visibility_access_allowed(
            owner,
            tc.viewed_source(),
            tc.defs.visibility(declaration),
        )
}

/// Match the checker's spawn restriction by declaration, including imports.
fn is_service_interface(output: &hew_types::TypeCheckOutput, id: hew_types::NominalId) -> bool {
    output
        .actor_protocol_descriptors
        .get(output.defs.path(id.declaration()))
        .is_some_and(|protocol| protocol.is_interface)
}

#[cfg(test)]
mod tests {
    use super::{token_modifiers, token_types};

    #[test]
    fn semantic_token_legends_match_indices_and_bits() {
        let expected_types = [
            (token_types::KEYWORD, "keyword"),
            (token_types::TYPE, "type"),
            (token_types::FUNCTION, "function"),
            (token_types::VARIABLE, "variable"),
            (token_types::NUMBER, "number"),
            (token_types::STRING, "string"),
            (token_types::OPERATOR, "operator"),
            (token_types::COMMENT, "comment"),
            (token_types::NAMESPACE, "namespace"),
            (token_types::PROPERTY, "property"),
            (token_types::ENUM_MEMBER, "enumMember"),
            (token_types::METHOD, "method"),
            (token_types::PARAMETER, "parameter"),
            (token_types::TYPE_PARAMETER, "typeParameter"),
        ];
        assert_eq!(token_types::LEGEND.len(), expected_types.len());
        for (index, name) in expected_types {
            assert_eq!(token_types::LEGEND[index as usize], name);
        }

        let expected_modifiers = [
            (token_modifiers::DECLARATION, "declaration"),
            (token_modifiers::READONLY, "readonly"),
        ];
        assert_eq!(token_modifiers::LEGEND.len(), expected_modifiers.len());
        for (bit, name) in expected_modifiers {
            assert!(bit.is_power_of_two());
            assert_eq!(token_modifiers::LEGEND[bit.trailing_zeros() as usize], name);
        }
    }
}
