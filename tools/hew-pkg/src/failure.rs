//! How a `hew` command reports that it could not do what it was asked.
//!
//! Every such failure has a stable code with a reference page, like a
//! compiler error, and an exit status that says whose problem it is. As text
//! it goes to stderr; with `--format json` or `HEW_FORMAT=json` it is one
//! JSON document on stdout.

use std::fmt;
use std::sync::atomic::{AtomicBool, Ordering};

/// Version of the JSON document a failed command prints.
pub const SCHEMA: &str = "hew.error/1";

/// What went wrong, as far as a caller deciding what to do next needs to know.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// The command line asks for something that does not exist or fit together.
    Usage,
    /// The command has moved to another name.
    Moved,
    /// There is no package here.
    NoManifest,
    /// `hew.toml` cannot be used.
    Manifest,
    /// The dependencies cannot be installed as declared or locked.
    Dependencies,
    /// A named package, version or dependency does not exist.
    PackageNotFound,
    /// The registry could not be reached, or refused the request.
    Registry,
    /// The command needs a registry login.
    NotLoggedIn,
    /// The compiled program could not be linked.
    Link,
    /// A tool that Hew needs is missing or does not run.
    Toolchain,
    /// A file or directory cannot be read or written.
    File,
    /// The command ran and failed for a reason of its own.
    Command,
}

/// The machine, network or toolchain is the problem, not the program.
pub const ENVIRONMENT_EXIT: i32 = 5;

impl Kind {
    /// The stable code, which `hew explain` accepts.
    #[must_use]
    pub const fn code(self) -> &'static str {
        match self {
            Self::Usage => "E_USAGE",
            Self::Moved => "E_COMMAND_MOVED",
            Self::NoManifest => "E_NO_MANIFEST",
            Self::Manifest => "E_MANIFEST",
            Self::Dependencies => "E_DEPENDENCY_INSTALL",
            Self::PackageNotFound => "E_PACKAGE_NOT_FOUND",
            Self::Registry => "E_REGISTRY",
            Self::NotLoggedIn => "E_NOT_LOGGED_IN",
            Self::Link => "E_LINK",
            Self::Toolchain => "E_TOOLCHAIN",
            Self::File => "E_FILE_ACCESS",
            Self::Command => "E_COMMAND_FAILED",
        }
    }

    /// The process exit status: 1 for the subject of the command, 2 for its
    /// command line and [`ENVIRONMENT_EXIT`] for the environment. The
    /// compiler adds 3 for its limitations and 4 for its internal errors.
    #[must_use]
    pub const fn exit_code(self) -> i32 {
        match self {
            Self::Usage | Self::Moved | Self::NoManifest => 2,
            Self::Manifest
            | Self::Dependencies
            | Self::PackageNotFound
            | Self::Link
            | Self::Command => 1,
            Self::Registry | Self::NotLoggedIn | Self::Toolchain | Self::File => ENVIRONMENT_EXIT,
        }
    }
}

/// One reported failure.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Failure {
    pub kind: Kind,
    pub message: String,
    /// The source file it is about, if there is one.
    pub file: Option<String>,
    /// What to do about it, one step per entry.
    pub help: Vec<String>,
}

static JSON: AtomicBool = AtomicBool::new(false);

/// Report failures as JSON for the rest of this process.
pub fn use_json(json: bool) {
    JSON.store(json, Ordering::Relaxed);
}

/// Whether the command on this thread reports failures as JSON.
#[must_use]
pub fn json() -> bool {
    hew_compile::command::json().unwrap_or_else(|| JSON.load(Ordering::Relaxed))
}

impl Failure {
    pub fn new(kind: Kind, message: impl fmt::Display) -> Self {
        Self {
            kind,
            message: message.to_string(),
            file: None,
            help: Vec::new(),
        }
    }

    #[must_use]
    pub fn file(mut self, file: impl fmt::Display) -> Self {
        self.file = Some(file.to_string());
        self
    }

    #[must_use]
    pub fn help(mut self, help: impl Into<String>) -> Self {
        self.help.push(help.into());
        self
    }

    /// The document printed with `--format json`.
    #[must_use]
    pub fn to_json(&self) -> serde_json::Value {
        serde_json::json!({
            "schema": SCHEMA,
            "kind": "error",
            "code": self.kind.code(),
            "message": self.message,
            "help": self.help,
            "exit_code": self.kind.exit_code(),
        })
    }

    /// Print the failure in the format this process reports in.
    pub fn report(&self) {
        if json() {
            hew_compile::outln!("{}", self.to_json());
        } else {
            hew_compile::errln!("{self}");
        }
    }

    /// Print the failure and end the process with its exit status.
    pub fn exit(&self) -> ! {
        self.report();
        hew_compile::command::exit(self.kind.exit_code())
    }
}

impl fmt::Display for Failure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "error[{}]: {}", self.kind.code(), self.message)?;
        for help in &self.help {
            write!(f, "\n  = help: {help}")?;
        }
        Ok(())
    }
}

impl std::error::Error for Failure {}

/// A plain message from a dependency operation is about the dependencies.
impl From<String> for Failure {
    fn from(message: String) -> Self {
        Self::new(Kind::Dependencies, message)
    }
}

impl From<&crate::client::ApiError> for Kind {
    fn from(error: &crate::client::ApiError) -> Self {
        match error {
            crate::client::ApiError::NotAuthenticated => Self::NotLoggedIn,
            crate::client::ApiError::Server { status: 404, .. } => Self::PackageNotFound,
            _ => Self::Registry,
        }
    }
}

impl From<&crate::publish::PublishError> for Kind {
    fn from(error: &crate::publish::PublishError) -> Self {
        use crate::publish::PublishError;
        match error {
            PublishError::Auth(_) => Self::NotLoggedIn,
            PublishError::Key(_) => Self::File,
            PublishError::Query(_) | PublishError::Remote(_) | PublishError::Readback { .. } => {
                Self::Registry
            }
            PublishError::Several(errors) => errors.first().map_or(Self::Command, Self::from),
            PublishError::Invalid(_) | PublishError::Drift { .. } => Self::Command,
        }
    }
}

/// Report a failure without further help and end the process.
pub fn exit(kind: Kind, message: impl fmt::Display) -> ! {
    Failure::new(kind, message).exit()
}
