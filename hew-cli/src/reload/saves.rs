//! Noticing that a file was saved.
//!
//! File events cannot answer that on every system. `kqueue` reports no write to
//! a file in a watched directory and may name another file than the one that
//! appeared, and macOS may drop events while a directory is added. The files
//! themselves are looked at instead.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

/// Two changes to a directory this close may leave it with the same time.
const TIME_STEP: Duration = Duration::from_secs(1);

/// How far the time of a file may lag behind the clock.
const CLOCK_LAG: Duration = Duration::from_millis(20);

/// What tells one save of a file from the next.
#[derive(Debug, PartialEq, Eq)]
struct State {
    modified: SystemTime,
    length: u64,
    /// Editors save by renaming another file over this one.
    inode: u64,
}

impl State {
    /// The state of no file.
    const UNKNOWN: Self = Self {
        modified: UNIX_EPOCH,
        length: 0,
        inode: 0,
    };

    fn of(path: &Path) -> Option<Self> {
        use std::os::unix::fs::MetadataExt;
        let metadata = path.metadata().ok()?;
        Some(Self {
            modified: metadata.modified().ok()?,
            length: metadata.len(),
            inode: metadata.ino(),
        })
    }
}

/// A directory and what was in it when it was last looked at.
struct Directory {
    state: Option<State>,
    entries: BTreeSet<PathBuf>,
}

impl Directory {
    fn of(path: &Path) -> Self {
        // A file that appears between the two is listed again later.
        let state = State::of(path);
        let entries = std::fs::read_dir(path)
            .into_iter()
            .flatten()
            .filter_map(|entry| Some(entry.ok()?.path()))
            .collect();
        Self { state, entries }
    }

    /// Whether `path` holds the same files as it did.
    fn is_same(&self, path: &Path) -> bool {
        let state = State::of(path);
        self.state == state
            && state.is_none_or(|state| state.modified.elapsed().is_ok_and(|age| age > TIME_STEP))
    }
}

/// The files of a program as its last compile, or a later look, found them.
pub(super) struct Saves {
    /// A file with this time or a later one may have been saved after the last
    /// compile began.
    read_at: SystemTime,
    files: BTreeMap<PathBuf, Option<State>>,
    directories: BTreeMap<PathBuf, Directory>,
}

impl Saves {
    pub(super) fn new() -> Self {
        Self {
            read_at: UNIX_EPOCH,
            files: BTreeMap::new(),
            directories: BTreeMap::new(),
        }
    }

    /// Start a compile that is about to read `files`, as far as they are known.
    pub(super) fn begin<'a>(&mut self, files: impl Iterator<Item = &'a PathBuf>) {
        self.read_at = SystemTime::now() - CLOCK_LAG;
        self.files.clear();
        for path in files {
            self.files.insert(path.clone(), State::of(path));
            if let Some(directory) = path.parent() {
                self.directories
                    .entry(directory.to_path_buf())
                    .or_insert_with(|| Directory::of(directory));
            }
        }
    }

    /// Note that the compile found `path`, which may be gone or saved again by
    /// now.
    pub(super) fn found(&mut self, path: &Path) {
        self.files.entry(path.to_path_buf()).or_insert_with(|| {
            State::of(path)
                .filter(|state| state.modified < self.read_at)
                .or(Some(State::UNKNOWN))
        });
    }

    /// Those of `files` that were saved, added or removed since the last look
    /// or compile.
    pub(super) fn changed<'a>(&mut self, files: impl Iterator<Item = &'a PathBuf>) -> Vec<PathBuf> {
        let mut changed = Vec::new();
        for path in files {
            let now = State::of(path);
            let differs = match self.files.get(path) {
                Some(before) => *before != now,
                // The last compile was the first to need this file.
                None => now.as_ref().is_some_and(|now| now.modified >= self.read_at),
            };
            if differs {
                changed.push(path.clone());
            }
            self.files.insert(path.clone(), now);
        }
        changed
    }

    /// What appeared beside `files` since the last look, or since the last
    /// compile in a directory that was not looked at before.
    pub(super) fn appeared<'a>(
        &mut self,
        files: impl Iterator<Item = &'a PathBuf>,
    ) -> Vec<PathBuf> {
        let directories: BTreeSet<_> = files.filter_map(|path| path.parent()).collect();
        self.directories
            .retain(|path, _| directories.contains(path.as_path()));
        let mut appeared = Vec::new();
        for path in directories {
            let before = self.directories.get(path);
            if before.is_some_and(|before| before.is_same(path)) {
                continue;
            }
            let now = Directory::of(path);
            let is_new = |entry: &&PathBuf| match before {
                Some(before) => !before.entries.contains(*entry),
                None => State::of(entry).is_some_and(|state| state.modified >= self.read_at),
            };
            appeared.extend(now.entries.iter().filter(is_new).cloned());
            self.directories.insert(path.to_path_buf(), now);
        }
        appeared
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_way_to_save_a_file_is_noticed_once() {
        let directory = tempfile::tempdir().expect("create directory");
        let [file, other] = ["app.hew", "other"].map(|name| directory.path().join(name));
        std::fs::write(&file, "one").expect("write file");
        let known = [file.clone()];
        let mut saves = Saves::new();
        saves.begin(known.iter());
        assert!(saves.changed(known.iter()).is_empty());

        std::fs::write(&file, "in place").expect("write file");
        assert_eq!(saves.changed(known.iter()), known);
        assert!(saves.changed(known.iter()).is_empty());

        // Same length and time, as a copied older version may have.
        let modified = file.metadata().and_then(|file| file.modified());
        std::fs::write(&other, "IN PLACE").expect("write file");
        std::fs::File::options()
            .write(true)
            .open(&other)
            .and_then(|other| other.set_modified(modified.expect("read time")))
            .expect("set time");
        std::fs::rename(&other, &file).expect("rename file");
        assert_eq!(saves.changed(known.iter()), known);

        std::fs::remove_file(&file).expect("remove file");
        assert_eq!(saves.changed(known.iter()), known);
        assert!(saves.changed(known.iter()).is_empty());
    }

    #[test]
    fn a_file_that_went_away_during_its_first_compile_is_noticed() {
        let missing = [PathBuf::from("/nonexistent/module.hew")];
        let mut saves = Saves::new();
        saves.begin([].iter());
        saves.found(&missing[0]);
        assert_eq!(saves.changed(missing.iter()), missing);
    }

    #[test]
    fn files_that_appear_together_are_all_noticed() {
        let directory = tempfile::tempdir().expect("create directory");
        let [file, first, second, third] =
            ["app.hew", "a.hew", "b.txt", "c.hew"].map(|name| directory.path().join(name));
        std::fs::write(&file, "").expect("write file");
        let known = [file];
        let mut saves = Saves::new();
        saves.begin(known.iter());
        assert!(saves.appeared(known.iter()).is_empty());
        std::fs::write(&first, "").expect("write file");
        std::fs::write(&second, "").expect("write file");
        assert_eq!(saves.appeared(known.iter()), [first, second]);
        std::fs::write(&third, "").expect("write file");
        assert_eq!(saves.appeared(known.iter()), [third]);
        assert!(saves.appeared(known.iter()).is_empty());
    }
}
