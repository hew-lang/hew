//! What a frontend run asked the file system.
//!
//! A program follows from its sources and from where they were found: an
//! import takes the first candidate that exists, a directory module takes the
//! files beside its entry, and a package is the nearest folder with a manifest.
//! A run that would get the same answers again gives the same result.

use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

/// One question and the answer that a run got.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Observation {
    pub(crate) path: PathBuf,
    pub(crate) answer: Answer,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub(crate) enum Answer {
    /// The fingerprint of a file's contents, or none if it could not be read.
    Contents(Option<String>),
    /// Whether the path is a file.
    File(bool),
    /// The path with its links resolved, or none if nothing is there.
    Resolved(Option<PathBuf>),
    /// The path with the links of its existing part resolved. The rest may
    /// come to exist without changing this.
    Identity(Option<PathBuf>),
    /// The fingerprint of the names of the Hew sources in a folder.
    Sources(String),
}

impl Answer {
    pub(crate) fn contents(path: &Path) -> Self {
        Self::Contents(
            std::fs::read(path)
                .ok()
                .map(|contents| crate::source_fingerprint(&contents)),
        )
    }

    pub(crate) fn file(path: &Path) -> Self {
        Self::File(path.is_file())
    }

    pub(crate) fn resolved(path: &Path) -> Self {
        Self::Resolved(path.canonicalize().ok())
    }

    pub(crate) fn sources(directory: &Path) -> Self {
        Self::listed(&hew_types::module_registry::filesystem_dir_listing(
            directory,
        ))
    }

    /// A program may write other files beside its sources.
    pub(crate) fn listed(files: &[PathBuf]) -> Self {
        let mut names = files
            .iter()
            .filter(|path| path.extension().is_some_and(|extension| extension == "hew"))
            .filter_map(|path| path.file_name())
            .collect::<Vec<_>>();
        names.sort_unstable();
        let mut text = Vec::new();
        for name in names {
            text.extend(name.as_encoded_bytes());
            text.push(0);
        }
        Self::Sources(crate::source_fingerprint(&text))
    }
}

impl Observation {
    /// The contents of a file that a build read outside the frontend.
    #[must_use]
    pub fn contents(path: PathBuf) -> Self {
        let answer = Answer::contents(&path);
        Self { path, answer }
    }

    /// Whether a build found a file at `path`.
    #[must_use]
    pub fn file(path: PathBuf, found: bool) -> Self {
        Self {
            path,
            answer: Answer::File(found),
        }
    }

    /// Whether the file system still gives this answer.
    #[must_use]
    pub fn holds(&self) -> bool {
        self.answer
            == match &self.answer {
                Answer::Contents(_) => Answer::contents(&self.path),
                Answer::File(_) => Answer::file(&self.path),
                Answer::Resolved(_) => Answer::resolved(&self.path),
                Answer::Identity(_) => {
                    Answer::Identity(crate::source_set::disk_identity(&self.path))
                }
                Answer::Sources(_) => Answer::sources(&self.path),
            }
    }
}
