//! Format-neutral serialization for Hew data.
//!
//! The compiler emits demanded encode and decode walks per concrete data type
//! and format. An encode walk drives a [`Sink`] with structural events; a decode
//! walk pulls the same structure from a [`Source`]. The five formats differ
//! only in how the sink spells those events and how the source parses them:
//!
//! - text formats (JSON, YAML, TOML) key records and variants by their text key,
//!   write `bytes` as padded base64, and write a map whose keys are not
//!   `string` as a sequence of `[key, value]` pairs;
//! - binary formats (CBOR, `MessagePack`) key a tagged (`#[wire]`) record or enum
//!   by its integer tags and anything else by its text key.
//!
//! Output is deterministic: maps and sets are written in canonical order
//! (sorted by encoded key; CBOR uses the length-first rule of RFC 8949
//! §4.2.3). Every input format refuses duplicate map keys, bounds nesting at
//! [`MAX_DEPTH`], and reports failures as a [`DecodeError`] with the path of
//! the failing value.
//!
//! JSON encoding writes events directly into its output buffer. Other encoders
//! build a [`Value`] tree; decoders parse one and hand it out pull by pull.

#![expect(
    clippy::missing_panics_doc,
    reason = "Sink and Source panic only when a walk breaks the event grammar, a compiler defect"
)]

pub mod contract;
mod error;
mod formats;
mod json;
mod json_sink;
pub mod managed_tree;
#[cfg(feature = "markdown")]
pub mod markdown;
pub mod property;
pub mod protobuf;
mod sink;
mod source;
mod table;
pub mod typed;
mod value;
#[cfg(feature = "xml")]
pub mod xml;
pub mod yaml_value;

pub use error::DecodeError;
pub use json_sink::JsonSink;
pub use sink::Sink;
pub use source::Source;
pub use table::{Member, Table};
pub use value::Value;

/// The deepest container nesting any parser accepts. Every format but TOML
/// applies the same bound, so a document is refused identically in each. It is
/// the depth `serde_json` reads back (it refuses a 128th nested container), so
/// a document the codec or `msgpack.to_json` accepts is one `json.parse` reads.
pub const MAX_DEPTH: usize = 127;

/// The deepest nesting that TOML writes. Its parser bounds the keys of a table
/// header and the arrays of one value each at 80, so it reads whatever fits.
pub const MAX_TOML_DEPTH: usize = 80;

/// Counts the containers a writer has open, and latches when a document nests
/// deeper than its parser would read back.
#[derive(Debug)]
struct Depth {
    open: usize,
    limit: usize,
    exceeded: bool,
}

impl Depth {
    fn new(format: Format) -> Self {
        Self {
            open: 0,
            limit: if format == Format::Toml {
                MAX_TOML_DEPTH
            } else {
                MAX_DEPTH
            },
            exceeded: false,
        }
    }

    fn refusal(&self) -> Option<&'static str> {
        self.exceeded.then_some(if self.limit == MAX_TOML_DEPTH {
            "cannot encode: nesting exceeds the limit of 80"
        } else {
            "cannot encode: nesting exceeds the limit of 127"
        })
    }

    fn enter(&mut self, containers: usize) {
        self.open += containers;
        self.exceeded |= self.open > self.limit;
    }

    /// A map written as `[key, value]` pairs takes a second level, but only
    /// from its first entry: an empty one is a bare `[]`.
    fn enter_entry(&mut self, pairs: bool, levels: &mut usize) {
        if pairs && *levels == 1 {
            *levels = 2;
            self.enter(1);
        }
    }

    fn leave(&mut self, containers: usize) {
        self.open -= containers;
    }
}

/// A serialization format.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Format {
    Cbor,
    Json,
    Yaml,
    Toml,
    Msgpack,
}

impl Format {
    /// Text formats key by name and spell `bytes` as base64.
    #[must_use]
    pub fn is_text(self) -> bool {
        matches!(self, Self::Json | Self::Yaml | Self::Toml)
    }
}
