#[derive(Debug)]
pub enum CodegenError {
    Llvm(String),
    Unsupported(&'static str),
    FailClosed(String),
    FailClosedAt { msg: String, span: (u32, u32) },
    UnsupportedAt { msg: &'static str, span: (u32, u32) },
    LlvmVerify(String),
    TargetSetup { triple: String, reason: String },
    Link(String),
    Io(std::io::Error),
}
impl CodegenError {
    /// The output at `path` could not be written.
    #[cfg(feature = "llvm")]
    pub(crate) fn unwritable(path: &std::path::Path, reason: impl std::fmt::Display) -> Self {
        Self::Io(std::io::Error::other(format!(
            "cannot write `{}`: {}",
            path.display(),
            // LLVM's own messages print in quotes.
            reason.to_string().trim_matches('"')
        )))
    }

    /// Source byte range, when the emitter can attribute the failure.
    #[must_use]
    pub fn span(&self) -> Option<(u32, u32)> {
        match self {
            Self::FailClosedAt { span, .. } | Self::UnsupportedAt { span, .. } => Some(*span),
            _ => None,
        }
    }
}
impl std::fmt::Display for CodegenError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Llvm(message) => write!(f, "llvm: {message}"),
            Self::Unsupported(message) | Self::UnsupportedAt { msg: message, .. } => {
                write!(f, "unsupported construct: {message}")
            }
            Self::FailClosed(message) | Self::FailClosedAt { msg: message, .. } => {
                write!(f, "fail-closed: {message}")
            }
            Self::LlvmVerify(message) => write!(f, "llvm verify rejected module: {message}"),
            Self::TargetSetup { triple, reason } => {
                write!(f, "target setup for `{triple}` failed: {reason}")
            }
            Self::Link(message) => write!(f, "link: {message}"),
            Self::Io(error) => write!(f, "{error}"),
        }
    }
}
impl std::error::Error for CodegenError {}
impl From<std::io::Error> for CodegenError {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}
pub(crate) type CodegenResult<T> = Result<T, CodegenError>;
pub(crate) trait LlvmResultExt<T> {
    fn llvm_ctx(self, context: &'static str) -> CodegenResult<T>;
}
impl<T, E: std::fmt::Debug> LlvmResultExt<T> for Result<T, E> {
    fn llvm_ctx(self, context: &'static str) -> CodegenResult<T> {
        self.map_err(|error| CodegenError::Llvm(format!("{context}: {error:?}")))
    }
}
/// The private process-entry body symbol. The platform entry remains an adapter.
#[must_use]
pub fn entry_body_symbol_for_triple(triple: &str) -> &'static str {
    if triple.starts_with("wasm32") {
        "__original_main"
    } else {
        "__hew_main_body"
    }
}
