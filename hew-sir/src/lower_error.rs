//! Failures produced by semantic lowering, before a body can be published.

/// A source ownership rule enforced by SIR's place and loan facts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SirOwnershipError {
    ConsumeBorrowed,
    GuardConsume,
    InvalidGeneratorSend,
    MutateBorrowed,
    PartialConsume,
    ReceiverHole,
    UnsettledSeat,
    UnsettledLocal,
    UseAfterMove,
}

impl SirOwnershipError {
    #[must_use]
    pub const fn code(self) -> &'static str {
        match self {
            Self::ConsumeBorrowed => "E_OWN_CONSUME_BORROWED",
            Self::GuardConsume => "E_OWN_GUARD_CONSUME",
            Self::InvalidGeneratorSend => "InvalidSend",
            Self::MutateBorrowed => "E_OWN_MUTATE_BORROWED",
            Self::PartialConsume => "E_OWN_PARTIAL_CONSUME",
            Self::ReceiverHole => "E_OWN_RECEIVER_HOLE",
            Self::UnsettledSeat => "E_OWN_UNSETTLED_SEAT",
            Self::UnsettledLocal => "E_OWN_UNSETTLED_LOCAL",
            Self::UseAfterMove => "E_OWN_USE_AFTER_MOVE",
        }
    }
}

/// A secondary label on an ownership refusal: the step that can fail which
/// left the refused place empty, or the construct that continued after it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SirRefusalNote {
    pub span: hew_parser::ast::Span,
    pub message: String,
}

/// The producer's classification survives every lowering call and the driver
/// boundary. Drivers must not recover a category from diagnostic text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SirLoweringError {
    /// Checked HIR or an intermediate semantic contract is incomplete.
    Internal(String),
    /// SIR's ownership facts reject the source operation at `span`, when
    /// the step is known. `step` labels a second place the refusal names.
    Ownership {
        kind: SirOwnershipError,
        message: String,
        span: Option<hew_parser::ast::Span>,
        step: Option<Box<SirRefusalNote>>,
    },
    /// A finite compiler resource budget was exhausted.
    Limit(String),
}

impl SirLoweringError {
    #[must_use]
    pub fn with_context(self, context: &str) -> Self {
        let message = format!("{context}: {}", self.message());
        match self {
            Self::Internal(_) => Self::Internal(message),
            Self::Ownership {
                kind, span, step, ..
            } => Self::Ownership {
                kind,
                message,
                span,
                step,
            },
            Self::Limit(_) => Self::Limit(message),
        }
    }

    /// Name `span` as the refused step when the refusal has none yet.
    #[must_use]
    pub fn at(mut self, at: Option<hew_parser::ast::Span>) -> Self {
        if let Self::Ownership { span, .. } = &mut self {
            if span.is_none() {
                *span = at;
            }
        }
        self
    }

    #[must_use]
    pub fn message(&self) -> &str {
        match self {
            Self::Internal(message) | Self::Limit(message) | Self::Ownership { message, .. } => {
                message
            }
        }
    }
}

impl From<String> for SirLoweringError {
    fn from(message: String) -> Self {
        Self::Internal(message)
    }
}

impl From<&str> for SirLoweringError {
    fn from(message: &str) -> Self {
        Self::Internal(message.to_owned())
    }
}

impl std::fmt::Display for SirLoweringError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Self::Ownership { kind, .. } = self {
            write!(formatter, "{}: ", kind.code())?;
        }
        formatter.write_str(self.message())
    }
}

impl std::error::Error for SirLoweringError {}
