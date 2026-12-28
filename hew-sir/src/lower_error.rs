//! Failures produced by semantic lowering, before a body can be published.

/// A source rule enforced by SIR's ownership or effect analysis.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SirOwnershipError {
    BudgetUndescribed,
    CloseReceiver,
    ConsumeBorrowed,
    DeferredSuspend,
    ExternOwnership,
    GuardConsume,
    LinearElementRelease,
    LinearErasure,
    LinearSeatOverwrite,
    MutateBorrowed,
    PartialConsume,
    ReceiverHole,
    UnsettledSeat,
    UnsettledLocal,
    UseAfterMove,
}

impl SirOwnershipError {
    /// Every SIR ownership refusal variant, in declaration order.
    pub const ALL: &'static [Self] = &[
        Self::BudgetUndescribed,
        Self::CloseReceiver,
        Self::ConsumeBorrowed,
        Self::DeferredSuspend,
        Self::ExternOwnership,
        Self::GuardConsume,
        Self::LinearElementRelease,
        Self::LinearErasure,
        Self::LinearSeatOverwrite,
        Self::MutateBorrowed,
        Self::PartialConsume,
        Self::ReceiverHole,
        Self::UnsettledSeat,
        Self::UnsettledLocal,
        Self::UseAfterMove,
    ];

    #[must_use]
    pub const fn code(self) -> &'static str {
        match self {
            Self::BudgetUndescribed => "E_MAX_HEAP_UNDESCRIBED",
            Self::CloseReceiver => "E_OWN_CLOSE_RECEIVER",
            Self::ConsumeBorrowed => "E_OWN_CONSUME_BORROWED",
            Self::DeferredSuspend => "E_DEFER_SUSPENDS",
            Self::ExternOwnership => "E_EXTERN_OWNERSHIP",
            Self::GuardConsume => "E_OWN_GUARD_CONSUME",
            Self::LinearElementRelease => "E_OWN_ELEMENT_RELEASE",
            Self::LinearErasure => "E_OWN_LINEAR_ERASURE",
            Self::LinearSeatOverwrite => "E_MUST_CONSUME",
            Self::MutateBorrowed => "E_OWN_MUTATE_BORROWED",
            Self::PartialConsume => "E_OWN_PARTIAL_CONSUME",
            Self::ReceiverHole => "E_OWN_RECEIVER_HOLE",
            Self::UnsettledSeat => "E_OWN_UNSETTLED_SEAT",
            Self::UnsettledLocal => "E_OWN_UNSETTLED_LOCAL",
            Self::UseAfterMove => "E_OWN_USE_AFTER_MOVE",
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    pub const fn doc_summary(self) -> &'static str {
        match self {
            Self::BudgetUndescribed => {
                "A `#[max_heap]` actor field holds an opaque handle that keeps Hew values its heap budget cannot see."
            }
            Self::CloseReceiver => {
                "Opaque `close` body can finish without consuming its `consume self` receiver."
            }
            Self::ConsumeBorrowed => {
                "Consuming or moving a borrowed parameter, collection element, or non-owned place."
            }
            Self::DeferredSuspend => {
                "Deferred cleanup body may suspend, ask, or run an `await` point."
            }
            Self::ExternOwnership => {
                "An `extern` declaration disagrees with what the runtime symbol does with ownership of a parameter or result."
            }
            Self::GuardConsume => {
                "Consuming an owned value inside a match guard, where a failed guard would leave the binding empty."
            }
            Self::LinearElementRelease => {
                "Assigning or clearing collection elements of a linear type, which would release them implicitly."
            }
            Self::LinearErasure => {
                "Erasing a linear value into a trait object or a plain generator or function type."
            }
            Self::LinearSeatOverwrite => {
                "Assigning a linear actor state field that may still hold its value."
            }
            Self::MutateBorrowed => {
                "Mutating a borrowed parameter or place whose owner did not grant mutable access."
            }
            Self::PartialConsume => {
                "Moving a field or sub-place out of an owned aggregate without consuming or replacing the whole value."
            }
            Self::ReceiverHole => {
                "Leaving a `var self` receiver uninitialized across a step that may fail or exit."
            }
            Self::UnsettledSeat => {
                "Leaving an actor state field or persistent seat empty across a failure edge, suspension, or handler exit."
            }
            Self::UnsettledLocal => {
                "Leaving a local place only conditionally initialized at a join, read, or cleanup boundary."
            }
            Self::UseAfterMove => {
                "Reading, borrowing, or moving an owned local place after a previous move."
            }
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

/// What an ownership refusal names beyond its own span: a second place, and
/// source rewrites the analysis would accept.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SirRefusalDetail {
    pub step: Option<SirRefusalNote>,
    pub help: Vec<String>,
    /// The file the refusal's span indexes, when it is not the file of the
    /// refused body.
    pub source: Option<crate::FunctionSourceOrigin>,
}

impl SirRefusalDetail {
    /// A refusal that labels one more place.
    #[must_use]
    pub fn step(span: hew_parser::ast::Span, message: String) -> Option<Box<Self>> {
        Some(Box::new(Self {
            step: Some(SirRefusalNote { span, message }),
            help: Vec::new(),
            source: None,
        }))
    }
}

/// The producer's classification survives every lowering call and the driver
/// boundary. Drivers must not recover a category from diagnostic text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SirLoweringError {
    /// Checked HIR or an intermediate semantic contract is incomplete.
    Internal(String),
    /// SIR's ownership facts reject the source operation at `span`, when
    /// the step is known. `detail` carries what the refusal names beyond it.
    Ownership {
        kind: SirOwnershipError,
        message: String,
        span: Option<hew_parser::ast::Span>,
        detail: Option<Box<SirRefusalDetail>>,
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
                kind, span, detail, ..
            } => Self::Ownership {
                kind,
                message,
                span,
                detail,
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

    /// A transfer refusal labels the operand. Other ownership diagnostics
    /// keep the enclosing step's source point.
    pub(crate) fn at_transfer(self, span: &hew_parser::ast::Span) -> Self {
        if matches!(
            self,
            Self::Ownership {
                kind: SirOwnershipError::ConsumeBorrowed | SirOwnershipError::PartialConsume,
                ..
            }
        ) {
            self.at(Some(span.clone()))
        } else {
            self
        }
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

impl From<crate::CoercionRefusal> for SirLoweringError {
    fn from(refusal: crate::CoercionRefusal) -> Self {
        match refusal {
            crate::CoercionRefusal::LinearErasure(message) => Self::Ownership {
                kind: SirOwnershipError::LinearErasure,
                message,
                span: None,
                detail: None,
            },
            crate::CoercionRefusal::Contract(message) => Self::Internal(message),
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
