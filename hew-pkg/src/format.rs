//! The `--format` every command with text or JSON output takes.

use clap::{Args, ValueEnum};

/// The `--format` of every command whose output is text or JSON. The
/// `HEW_FORMAT` environment variable sets it for a whole session; the flag
/// wins over the variable.
///
/// For diagnostics, `text` is the human-readable rendering with source
/// context and `^^^` underlines, and `json` is a JSON array on stdout with
/// one object per diagnostic: a stable `code`, `severity`, `file`, `span`,
/// `message`, `notes` and machine-checked `fixes`, mirroring the LSP
/// diagnostic so tools can apply fixes without parsing prose.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, ValueEnum)]
pub enum OutputFormat {
    /// Human-readable text (default).
    #[default]
    Text,
    /// One JSON document on stdout.
    Json,
}

impl OutputFormat {
    #[must_use]
    pub fn is_json(self) -> bool {
        self == Self::Json
    }
}

/// The flag itself, for commands that print one result.
#[derive(Debug, Clone, Copy, Default, Args)]
pub struct FormatArgs {
    /// `json` prints the result as one JSON document on stdout.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

impl FormatArgs {
    #[must_use]
    pub fn is_json(self) -> bool {
        self.format.is_json()
    }
}
