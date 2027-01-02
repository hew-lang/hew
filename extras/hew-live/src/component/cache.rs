//! Immutable component bytes retained across host restarts.

use std::fmt::Write as _;
use std::fs::{self, File};
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};

use sha2::{Digest, Sha256};

/// A content-addressed store of portable component bytes. Loading always checks
/// the digest; execution still requires validation by the host's current engine.
/// Compiled native code is never deserialized from this store.
#[derive(Debug)]
pub struct ArtifactCache {
    directory: PathBuf,
    jobs: Option<JobStorage>,
}

#[derive(Debug)]
struct JobStorage {
    submitter: [u8; 32],
    capacity: usize,
    max_bytes: usize,
}

const STAGING: &str = ".hew-job-stage-";

// The same bytes can be present in more than one trust domain. A hit in
// the compiled cache requires the same grant as a read from disk.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct CacheKey {
    submitter: Option<[u8; 32]>,
    digest: [u8; 32],
}

impl ArtifactCache {
    /// Open or create a persistent component directory.
    ///
    /// # Errors
    /// Returns filesystem errors creating the directory.
    pub fn open(directory: impl AsRef<Path>) -> io::Result<Self> {
        fs::create_dir_all(directory.as_ref())?;
        Ok(Self {
            directory: directory.as_ref().to_owned(),
            jobs: None,
        })
    }

    pub(super) fn open_jobs(
        &self,
        identity: &str,
        policy: &super::host::HostPolicy,
    ) -> io::Result<Self> {
        let submitter = digest(identity.as_bytes());
        let mut cache = Self::open(self.directory.join("jobs").join(format_digest(submitter)))?;
        cache.jobs = Some(JobStorage {
            submitter,
            capacity: policy.max_prepared_components,
            max_bytes: policy.max_component_bytes,
        });
        cache.reserve(None)?;
        Ok(cache)
    }

    pub(super) fn key(&self, digest: [u8; 32]) -> CacheKey {
        CacheKey {
            submitter: self.jobs.as_ref().map(|jobs| jobs.submitter),
            digest,
        }
    }

    // Only disposable job entries are eligible. Serialize writers, including
    // other processes sharing this directory, through the atomic rename.
    // Readers verify their own open file and can finish after eviction.
    fn reserve(&self, incoming: Option<&Path>) -> io::Result<Option<File>> {
        let Some(jobs) = &self.jobs else {
            return Ok(None);
        };
        let lock = File::options()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(self.directory.join(".hew-job-lock"))?;
        lock.lock()?;
        let mut entries = Vec::new();
        for entry in fs::read_dir(&self.directory)? {
            let entry = entry?;
            if !entry.file_type()?.is_file() {
                continue;
            }
            let name = entry.file_name();
            let Some(name) = name.to_str() else { continue };
            if name.strip_prefix(STAGING).is_some_and(|suffix| {
                suffix.len() == 6 && suffix.bytes().all(|c| c.is_ascii_alphanumeric())
            }) {
                fs::remove_file(entry.path())?;
                continue;
            }
            let Some(stem) = name.strip_suffix(".wasm") else {
                continue;
            };
            // Only a canonical key from this cache is disposable.
            let Ok(id) = parse_digest(stem) else { continue };
            if format_digest(id) != stem {
                continue;
            }
            let path = entry.path();
            if Some(path.as_path()) == incoming {
                continue;
            }
            let metadata = entry.metadata()?;
            if metadata.len() > jobs.max_bytes as u64 {
                fs::remove_file(path)?;
            } else {
                entries.push((metadata.modified()?, path));
            }
        }
        let keep = jobs
            .capacity
            .saturating_sub(usize::from(incoming.is_some()));
        if entries.len() > keep {
            entries.sort_unstable();
            let remove = entries.len() - keep;
            for (_, path) in entries.into_iter().take(remove) {
                fs::remove_file(path)?;
            }
        }
        Ok(Some(lock))
    }

    /// Read a complete artefact and verify its content identity.
    ///
    /// # Errors
    /// Returns filesystem errors or `InvalidData` for corrupted bytes.
    pub fn load(&self, expected: [u8; 32]) -> io::Result<Vec<u8>> {
        self.load_limited(expected, usize::MAX)
    }

    pub(super) fn load_limited(&self, expected: [u8; 32], maximum: usize) -> io::Result<Vec<u8>> {
        let file = File::open(self.path(expected))?;
        if file.metadata()?.len() > maximum as u64 {
            return Err(io::Error::new(
                io::ErrorKind::FileTooLarge,
                "cached component exceeds host policy",
            ));
        }
        let mut bytes = Vec::new();
        file.take((maximum as u64).saturating_add(1))
            .read_to_end(&mut bytes)?;
        if bytes.len() > maximum {
            return Err(io::Error::new(
                io::ErrorKind::FileTooLarge,
                "cached component exceeds host policy",
            ));
        }
        if digest(&bytes) != expected {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "cached component digest does not match its content",
            ));
        }
        Ok(bytes)
    }

    pub(super) fn insert(&self, bytes: &[u8], expected: [u8; 32]) -> io::Result<()> {
        let path = self.path(expected);
        let _reservation = self.reserve(Some(&path))?;
        let mut staged = if self.jobs.is_some() {
            tempfile::Builder::new()
                .prefix(STAGING)
                .rand_bytes(6)
                .tempfile_in(&self.directory)?
        } else {
            tempfile::NamedTempFile::new_in(&self.directory)?
        };
        staged.write_all(bytes)?;
        staged.as_file().sync_all()?;
        match staged.persist_noclobber(&path) {
            Ok(_) => {}
            Err(error) if error.error.kind() == io::ErrorKind::AlreadyExists => {
                match self.load_limited(expected, bytes.len()) {
                    Ok(_) => return Ok(()),
                    Err(problem)
                        if matches!(
                            problem.kind(),
                            io::ErrorKind::InvalidData | io::ErrorKind::FileTooLarge
                        ) && digest(bytes) == expected =>
                    {
                        // An explicit, validated upload can replace a damaged
                        // copy of these same bytes. A reader sees one complete
                        // file and still verifies its digest before use.
                        error.file.persist(&path).map_err(|e| e.error)?;
                    }
                    Err(problem) => return Err(problem),
                }
            }
            Err(error) => return Err(error.error),
        }
        #[cfg(unix)]
        File::open(&self.directory)?.sync_all()?;
        Ok(())
    }

    fn path(&self, digest: [u8; 32]) -> PathBuf {
        let mut name = format_digest(digest);
        name.push_str(".wasm");
        self.directory.join(name)
    }
}

/// Read a component identity as exactly 32 hexadecimal bytes.
///
/// # Errors
/// Returns an error for any other spelling or length.
pub fn parse_digest(value: &str) -> Result<[u8; 32], Box<dyn std::error::Error + Send + Sync>> {
    // `from_str_radix` alone accepts a leading `+`, so check every digit.
    if value.len() != 64 || !value.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        return Err("component identity must contain 64 hexadecimal digits".into());
    }
    let mut digest = [0; 32];
    for (index, byte) in digest.iter_mut().enumerate() {
        *byte = u8::from_str_radix(&value[index * 2..index * 2 + 2], 16)?;
    }
    Ok(digest)
}

/// Encode a portable component's content identity.
#[must_use]
pub fn format_digest(digest: [u8; 32]) -> String {
    let mut text = String::with_capacity(64);
    for byte in digest {
        let _ = write!(text, "{byte:02x}");
    }
    text
}

pub(super) fn digest(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_submitters_own_job_entries_are_reclaimed() {
        let directory = tempfile::tempdir().unwrap();
        let deployments = ArtifactCache::open(directory.path()).unwrap();
        let policy = super::super::host::HostPolicy {
            max_prepared_components: 2,
            max_component_bytes: 8,
            ..Default::default()
        };
        let first = deployments.open_jobs("first", &policy).unwrap();
        let second = deployments.open_jobs("second", &policy).unwrap();
        let original = digest(b"original");
        for cache in [&deployments, &first, &second] {
            cache.insert(b"original", original).unwrap();
        }
        // Force an unambiguous oldest entry even on coarse filesystems.
        File::options()
            .write(true)
            .open(first.path(original))
            .unwrap()
            .set_modified(std::time::UNIX_EPOCH + std::time::Duration::from_secs(1_000_000_000))
            .unwrap();
        let unowned = first.directory.join("my-filter.wasm");
        fs::write(&unowned, b"unrelated").unwrap();
        first.insert(b"second", digest(b"second")).unwrap();
        first.insert(b"second", digest(b"second")).unwrap();
        assert_eq!(first.load(original).unwrap(), b"original");
        first.insert(b"third", digest(b"third")).unwrap();
        assert_eq!(
            first.load(original).unwrap_err().kind(),
            io::ErrorKind::NotFound
        );
        assert_eq!(first.load(digest(b"second")).unwrap(), b"second");
        assert_eq!(second.load(original).unwrap(), b"original");
        assert_eq!(deployments.load(original).unwrap(), b"original");
        assert_eq!(fs::read(unowned).unwrap(), b"unrelated");

        let orphan = first.directory.join(format!("{STAGING}abc123"));
        fs::write(&orphan, b"partial").unwrap();
        let huge = first.path(digest(b"broken"));
        fs::write(&huge, b"oversized").unwrap();
        let reopened = deployments.open_jobs("first", &policy).unwrap();
        assert!(!orphan.exists() && !huge.exists());
        assert_eq!(reopened.load(digest(b"third")).unwrap(), b"third");
        reopened.insert(b"original", original).unwrap();
        assert_eq!(reopened.load(original).unwrap(), b"original");
    }

    #[test]
    fn independent_publishers_share_a_job_limit() {
        let directory = tempfile::tempdir().unwrap();
        let root = ArtifactCache::open(directory.path()).unwrap();
        let policy = super::super::host::HostPolicy {
            max_prepared_components: 2,
            ..Default::default()
        };
        let barrier = std::sync::Barrier::new(4);
        std::thread::scope(|scope| {
            for index in 0..4_u8 {
                let cache = root.open_jobs("peer", &policy).unwrap();
                let barrier = &barrier;
                scope.spawn(move || {
                    barrier.wait();
                    cache.insert(&[index], digest(&[index])).unwrap();
                });
            }
        });
        let path = root
            .directory
            .join("jobs")
            .join(format_digest(digest(b"peer")));
        let retained: Vec<_> = fs::read_dir(path)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .filter(|path| path.extension().is_some_and(|ext| ext == "wasm"))
            .collect();
        assert_eq!(retained.len(), 2);
        for path in retained {
            assert_eq!(
                format_digest(digest(&fs::read(&path).unwrap())),
                path.file_stem().unwrap().to_str().unwrap()
            );
        }
    }

    #[test]
    fn reopening_preserves_bytes_and_repeated_publication() {
        let directory = tempfile::tempdir().unwrap();
        let bytes = b"immutable component contents";
        let identity = digest(bytes);
        {
            let cache = ArtifactCache::open(directory.path()).unwrap();
            cache.insert(bytes, identity).unwrap();
            cache.insert(bytes, identity).unwrap();
        }
        let reopened = ArtifactCache::open(directory.path()).unwrap();
        assert_eq!(reopened.load(identity).unwrap(), bytes);
        assert_eq!(std::fs::read_dir(directory.path()).unwrap().count(), 1);
    }

    #[test]
    fn corruption_refuses_reads_until_the_matching_upload_repairs_it() {
        let directory = tempfile::tempdir().unwrap();
        let cache = ArtifactCache::open(directory.path()).unwrap();
        let bytes = b"original bytes";
        let identity = digest(bytes);
        cache.insert(bytes, identity).unwrap();
        for damaged in [&b"truncated"[..], b"larger than the original file"] {
            std::fs::write(cache.path(identity), damaged).unwrap();
            assert_eq!(
                cache.load(identity).unwrap_err().kind(),
                io::ErrorKind::InvalidData
            );
            assert!(cache.insert(b"wrong upload", identity).is_err());
            assert_eq!(std::fs::read(cache.path(identity)).unwrap(), damaged);
            cache.insert(bytes, identity).unwrap();
            assert_eq!(cache.load(identity).unwrap(), bytes);
        }
    }

    #[test]
    fn bounded_restore_refuses_before_reading_a_large_entry() {
        let directory = tempfile::tempdir().unwrap();
        let cache = ArtifactCache::open(directory.path()).unwrap();
        let bytes = b"component bytes";
        let identity = digest(bytes);
        cache.insert(bytes, identity).unwrap();
        assert_eq!(
            cache
                .load_limited(identity, bytes.len() - 1)
                .unwrap_err()
                .kind(),
            io::ErrorKind::FileTooLarge
        );
        assert_eq!(cache.load_limited(identity, bytes.len()).unwrap(), bytes);
    }
}
