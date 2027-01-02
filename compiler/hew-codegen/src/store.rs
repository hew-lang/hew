//! Build products kept on disk by key, for every build of one user.
//!
//! An entry is one file that carries its own checksum and appears complete or
//! not at all, so builds can share a store, and a damaged entry only means
//! that its product is made again. Nothing here fails a build: a store that
//! cannot be used is not used.

use std::fs::OpenOptions;
use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use sha2::{Digest as _, Sha256};

/// The entries used least recently go when there are more bytes than this.
const LIMIT: u64 = 1 << 30;

const CHECKSUM: usize = 32;

/// A folder of build products.
#[derive(Debug, Clone)]
pub struct Store {
    directory: PathBuf,
}

/// A product, and what its maker noted about it.
#[derive(Debug)]
pub struct Entry {
    bytes: Vec<u8>,
    product: usize,
}

impl Entry {
    #[must_use]
    pub fn notes(&self) -> &[u8] {
        &self.bytes[CHECKSUM + 8..self.product]
    }

    #[must_use]
    pub fn product(&self) -> &[u8] {
        &self.bytes[self.product..]
    }

    fn open(bytes: Vec<u8>) -> Option<Self> {
        let (checksum, rest) = bytes.split_at_checked(CHECKSUM)?;
        if Sha256::digest(rest)[..] != *checksum {
            return None;
        }
        let (notes, rest) = rest.split_first_chunk::<8>()?;
        let Ok(notes) = usize::try_from(u64::from_le_bytes(*notes)) else {
            return None;
        };
        rest.split_at_checked(notes)?;
        let product = CHECKSUM + 8 + notes;
        Some(Self { bytes, product })
    }
}

/// The key of a product that all of `parts` decide.
#[must_use]
pub fn key<'a>(parts: impl IntoIterator<Item = &'a [u8]>) -> String {
    let mut hash = Sha256::new();
    for part in parts {
        hash.update((part.len() as u64).to_le_bytes());
        hash.update(part);
    }
    hash.finalize()
        .iter()
        .fold(String::new(), |hex, byte| hex + &format!("{byte:02x}"))
}

impl Store {
    #[must_use]
    pub fn new(directory: PathBuf) -> Self {
        Self { directory }
    }

    #[must_use]
    pub fn load(&self, key: &str) -> Option<Entry> {
        let path = self.directory.join(key);
        // An entry that is not there, or cannot be read, is not kept.
        let Ok(bytes) = std::fs::read(&path) else {
            return None;
        };
        let entry = Entry::open(bytes);
        if entry.is_none() {
            let _ = std::fs::remove_file(path);
        } else if let Ok(file) = OpenOptions::new().write(true).open(path) {
            let _ = file.set_modified(SystemTime::now());
        }
        entry
    }

    pub fn keep(&self, key: &str, notes: &[u8], product: &[u8]) {
        let _ = self.write(key, notes, product);
    }

    fn write(&self, key: &str, notes: &[u8], product: &[u8]) -> std::io::Result<()> {
        let length = (notes.len() as u64).to_le_bytes();
        let mut hash = Sha256::new();
        for part in [&length[..], notes, product] {
            hash.update(part);
        }
        create_private(&self.directory)?;
        let mut entry = tempfile::Builder::new()
            .prefix("new-")
            .tempfile_in(&self.directory)?;
        for part in [&hash.finalize()[..], &length, notes, product] {
            entry.write_all(part)?;
        }
        entry.persist(self.directory.join(key))?;
        // Reading the folder takes longer than writing an entry, and only a
        // new key makes the store larger.
        if key.starts_with('0') {
            prune(&self.directory, LIMIT)?;
        }
        Ok(())
    }
}

/// Programs run from what is kept, so nobody else may write to it.
fn create_private(directory: &Path) -> std::io::Result<()> {
    let mut builder = std::fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt as _;
        builder.mode(0o700);
    }
    builder.create(directory)
}

/// Remove the entries used least recently until a quarter of `limit` is free.
fn prune(directory: &Path, limit: u64) -> std::io::Result<()> {
    let mut entries = Vec::new();
    let mut total = 0;
    for entry in std::fs::read_dir(directory)?.flatten() {
        if let Ok(meta) = entry.metadata() {
            total += meta.len();
            entries.push((meta.modified()?, meta.len(), entry.path()));
        }
    }
    if total <= limit {
        return Ok(());
    }
    entries.sort_unstable();
    for (_, bytes, path) in entries {
        if total <= limit / 4 * 3 {
            break;
        }
        if std::fs::remove_file(path).is_ok() {
            total -= bytes;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs::File;

    #[test]
    fn the_entries_used_least_recently_go_first() {
        let directory = tempfile::tempdir().unwrap();
        let used = |name: &str, age: u64| {
            let path = directory.path().join(name);
            std::fs::write(&path, [0; 100]).unwrap();
            let at = SystemTime::now() - std::time::Duration::from_secs(age);
            File::options()
                .write(true)
                .open(path)
                .and_then(|file| file.set_modified(at))
                .unwrap();
        };
        for (name, age) in [("a", 10), ("b", 40), ("c", 20), ("d", 30)] {
            used(name, age);
        }
        let left = || {
            let mut names = std::fs::read_dir(directory.path())
                .unwrap()
                .map(|entry| entry.unwrap().file_name().into_string().unwrap())
                .collect::<Vec<_>>();
            names.sort_unstable();
            names
        };
        prune(directory.path(), 400).unwrap();
        assert_eq!(left(), ["a", "b", "c", "d"]);
        prune(directory.path(), 300).unwrap();
        assert_eq!(left(), ["a", "c"]);
    }
}
