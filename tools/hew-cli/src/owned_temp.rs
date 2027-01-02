//! Temporary directories that many threads of one command create, such as the
//! ones `hew test` builds and runs its tests in. An interrupt that ends the
//! command removes those it still owns.

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, MutexGuard, PoisonError};

static OWNED: Mutex<BTreeSet<PathBuf>> = Mutex::new(BTreeSet::new());

pub(crate) fn owned() -> MutexGuard<'static, BTreeSet<PathBuf>> {
    OWNED.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Whether this command owns any temporary directory now.
pub(crate) fn in_use() -> bool {
    !owned().is_empty()
}

/// Whether `path`, which is canonical, lies in a directory this command owns.
pub(crate) fn contains(path: &Path) -> bool {
    owned().iter().any(|directory| {
        directory
            .canonicalize()
            .is_ok_and(|directory| path.starts_with(directory))
    })
}

/// A directory this command owns until it is dropped or kept.
pub(crate) struct OwnedTempDir {
    /// Absent only once kept.
    directory: Option<tempfile::TempDir>,
    path: PathBuf,
}

impl OwnedTempDir {
    /// Create a directory named `<prefix>XXXXXX` in the platform's temporary
    /// directory.
    pub(crate) fn create(prefix: &str) -> std::io::Result<Self> {
        // Held across the creation, so the end of the command either sees the
        // directory or prevents it.
        let mut owned = owned();
        let directory = tempfile::Builder::new().prefix(prefix).tempdir()?;
        let path = directory.path().to_path_buf();
        owned.insert(path.clone());
        Ok(Self {
            directory: Some(directory),
            path,
        })
    }

    pub(crate) fn path(&self) -> &Path {
        &self.path
    }

    /// Leave the directory for the user to look at.
    pub(crate) fn keep(mut self) -> PathBuf {
        if let Some(directory) = self.directory.take() {
            let _ = directory.keep();
        }
        self.path.clone()
    }
}

impl Drop for OwnedTempDir {
    fn drop(&mut self) {
        drop(self.directory.take());
        owned().remove(&self.path);
    }
}

/// Remove every directory still owned, as this process is about to end. None
/// can be created afterwards: a thread that tries waits for the end.
pub(crate) fn remove_for_exit() {
    let owned = std::mem::ManuallyDrop::new(owned());
    for directory in owned.iter() {
        // A compile on another thread can add a file while the tree goes.
        for _ in 0..20 {
            match std::fs::remove_dir_all(directory) {
                Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                    std::thread::sleep(std::time::Duration::from_millis(10));
                }
                _ => break,
            }
        }
    }
}
