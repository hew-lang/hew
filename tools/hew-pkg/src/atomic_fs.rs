use std::fs::{self, File, OpenOptions};
use std::io::{self, Write as _};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::SystemTime;

use rand::RngExt as _;

static TEMP_COUNTER: AtomicU64 = AtomicU64::new(0);
const RETAINED_SUPERSEDED_GENERATIONS: usize = 2;

pub fn write_atomic(path: &Path, content: &[u8], mode: u32) -> io::Result<()> {
    write_atomic_with_hook(path, content, mode, |_| Ok(()))
}

#[derive(Debug)]
pub struct StagedDir {
    path: PathBuf,
    active: bool,
}

impl StagedDir {
    pub fn new(target: &Path) -> io::Result<Self> {
        let parent = target.parent().ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::InvalidInput,
                "target has no parent directory",
            )
        })?;
        fs::create_dir_all(parent)?;

        for _ in 0..100 {
            let path = temp_path_for(target)?;
            match fs::create_dir(&path) {
                Ok(()) => return Ok(Self { path, active: true }),
                Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {}
                Err(error) => return Err(error),
            }
        }

        Err(io::Error::new(
            io::ErrorKind::AlreadyExists,
            "could not allocate a unique staging directory",
        ))
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    #[cfg(test)]
    pub fn publish(mut self, target: &Path) -> io::Result<PathBuf> {
        let pinned = self.publish_pinned_with_hooks(target, || Ok(()), || Ok(()))?;
        Ok(pinned.path().to_path_buf())
    }

    pub(crate) fn publish_pinned(mut self, target: &Path) -> io::Result<PinnedDir> {
        self.publish_pinned_with_hooks(target, || Ok(()), || Ok(()))
    }

    #[cfg(test)]
    fn publish_with_hook<F>(
        &mut self,
        target: &Path,
        before_pointer_replace: F,
    ) -> io::Result<PathBuf>
    where
        F: FnOnce() -> io::Result<()>,
    {
        let pinned = self.publish_pinned_with_hooks(target, before_pointer_replace, || Ok(()))?;
        Ok(pinned.path().to_path_buf())
    }

    #[cfg(test)]
    fn publish_with_hooks<B, A>(
        &mut self,
        target: &Path,
        before_pointer_replace: B,
        after_pointer_replace: A,
    ) -> io::Result<PathBuf>
    where
        B: FnOnce() -> io::Result<()>,
        A: FnOnce() -> io::Result<()>,
    {
        let pinned =
            self.publish_pinned_with_hooks(target, before_pointer_replace, after_pointer_replace)?;
        Ok(pinned.path().to_path_buf())
    }

    fn publish_pinned_with_hooks<B, A>(
        &mut self,
        target: &Path,
        before_pointer_replace: B,
        after_pointer_replace: A,
    ) -> io::Result<PinnedDir>
    where
        B: FnOnce() -> io::Result<()>,
        A: FnOnce() -> io::Result<()>,
    {
        let _slot_lock = lock_slot(target, LockMode::Exclusive, false)?
            .expect("a blocking lock acquisition always returns a guard");
        let generation = generation_path_for(target)?;
        fs::rename(&self.path, &generation)?;
        self.active = false;
        let mut ownership = RenamedGeneration::new(generation.clone());
        if let Err(error) = sync_parent_dir(&generation) {
            return Err(ownership.reclaim_after(error));
        }

        if let Err(error) = before_pointer_replace() {
            return Err(ownership.reclaim_after(error));
        }
        let lease_path = match generation_lease_path_for(&generation) {
            Ok(path) => path,
            Err(error) => return Err(ownership.reclaim_after(error)),
        };
        let generation_lock = match lock_file(&lease_path, LockMode::Shared, false) {
            Ok(Some(lock)) => lock,
            Ok(None) => unreachable!("a blocking lock acquisition always returns a guard"),
            Err(error) => return Err(ownership.reclaim_after(error)),
        };

        let Some(generation_name) = generation.file_name().and_then(|name| name.to_str()) else {
            return Err(ownership.reclaim_after(io::Error::new(
                io::ErrorKind::InvalidInput,
                "invalid generation name",
            )));
        };
        let pointer = pointer_path_for(target)?;
        let publish_result = write_atomic_with_commit_hook(
            &pointer,
            format!("{generation_name}\n").as_bytes(),
            0o644,
            || {
                ownership.release();
                after_pointer_replace()
            },
        );
        if let Err(error) = publish_result {
            if ownership.owned {
                match resolve_published_dir_with(target, read_pointer) {
                    Ok(active) if active == generation => ownership.release(),
                    Ok(_) => {}
                    Err(_) => ownership.release(),
                }
            }
            if ownership.owned {
                return Err(ownership.reclaim_after(error));
            }
            return Err(error);
        }
        ownership.release();
        cleanup_generations_locked(target);
        Ok(PinnedDir {
            path: generation,
            lease: Some(GenerationLease {
                lock: Some(generation_lock),
            }),
        })
    }
}

impl Drop for StagedDir {
    fn drop(&mut self) {
        if self.active {
            let _ = remove_entry(&self.path);
        }
    }
}

fn write_atomic_with_hook<F>(
    path: &Path,
    content: &[u8],
    mode: u32,
    before_rename: F,
) -> io::Result<()>
where
    F: FnOnce(&Path) -> io::Result<()>,
{
    write_atomic_with_hooks(path, content, mode, before_rename, || Ok(()))
}

fn write_atomic_with_commit_hook<F>(
    path: &Path,
    content: &[u8],
    mode: u32,
    after_replace: F,
) -> io::Result<()>
where
    F: FnOnce() -> io::Result<()>,
{
    write_atomic_with_hooks(path, content, mode, |_| Ok(()), after_replace)
}

fn write_atomic_with_hooks<B, A>(
    path: &Path,
    content: &[u8],
    mode: u32,
    before_rename: B,
    after_replace: A,
) -> io::Result<()>
where
    B: FnOnce(&Path) -> io::Result<()>,
    A: FnOnce() -> io::Result<()>,
{
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }

    let temp_path = temp_path_for(path)?;
    let mut file = create_temp_file(&temp_path, mode)?;
    let written = (|| -> io::Result<()> {
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt as _;
            file.set_permissions(fs::Permissions::from_mode(mode))?;
        }
        file.write_all(content)?;
        file.sync_all()
    })();
    drop(file);
    // The file can hold a secret, so a failure must not leave it behind.
    remove_on_error(&temp_path, written)?;

    before_rename(&temp_path)?;

    #[cfg(windows)]
    let replaced = replace_file(&temp_path, path, mode.trailing_zeros() >= 6);
    #[cfg(not(windows))]
    let replaced = replace_file(&temp_path, path);
    remove_on_error(&temp_path, replaced)?;
    after_replace()?;
    sync_parent_dir(path)?;
    Ok(())
}

fn remove_on_error(path: &Path, result: io::Result<()>) -> io::Result<()> {
    if result.is_err() {
        let _ = fs::remove_file(path);
    }
    result
}

#[derive(Debug)]
struct RenamedGeneration {
    path: PathBuf,
    owned: bool,
}

impl RenamedGeneration {
    fn new(path: PathBuf) -> Self {
        Self { path, owned: true }
    }

    fn release(&mut self) {
        self.owned = false;
    }

    fn reclaim_after(&mut self, publication_error: io::Error) -> io::Error {
        match remove_entry(&self.path) {
            Ok(()) => {
                self.owned = false;
                if let Err(sync_error) = sync_parent_dir(&self.path) {
                    return io::Error::other(format!(
                        "{publication_error}; never-active generation was removed but its parent could not be synchronized: {sync_error}"
                    ));
                }
                publication_error
            }
            Err(reclaim_error) => io::Error::other(format!(
                "{publication_error}; could not reclaim never-active generation {}: {reclaim_error}",
                self.path.display()
            )),
        }
    }
}

impl Drop for RenamedGeneration {
    fn drop(&mut self) {
        if self.owned {
            let _ = remove_entry(&self.path);
        }
    }
}

fn create_temp_file(path: &Path, mode: u32) -> io::Result<File> {
    #[cfg(windows)]
    if mode.trailing_zeros() >= 6 {
        return windows_security::create_restricted_temp_file(path);
    }

    let mut options = OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt as _;
        options.mode(mode);
    }
    #[cfg(not(unix))]
    let _ = mode;
    options.open(path)
}

fn temp_path_for(path: &Path) -> io::Result<PathBuf> {
    let file_name = path
        .file_name()
        .and_then(|name| name.to_str())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "path has no file name"))?;
    let counter = TEMP_COUNTER.fetch_add(1, Ordering::Relaxed);
    Ok(path.with_file_name(format!(".{file_name}.tmp-{}-{counter}", std::process::id())))
}

fn pointer_path_for(target: &Path) -> io::Result<PathBuf> {
    let file_name = target
        .file_name()
        .and_then(|name| name.to_str())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "path has no file name"))?;
    Ok(target.with_file_name(format!(".{file_name}.current")))
}

fn slot_lock_path_for(target: &Path) -> io::Result<PathBuf> {
    let file_name = target
        .file_name()
        .and_then(|name| name.to_str())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "path has no file name"))?;
    Ok(target.with_file_name(format!(".{file_name}.slot.lock")))
}

fn generation_lease_path_for(generation: &Path) -> io::Result<PathBuf> {
    let file_name = generation
        .file_name()
        .and_then(|name| name.to_str())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "path has no file name"))?;
    Ok(generation.with_file_name(format!("{file_name}.lease")))
}

fn generation_path_for(target: &Path) -> io::Result<PathBuf> {
    let mut rng = rand::rng();
    generation_path_for_with(target, || rng.random::<u128>())
}

fn generation_path_for_with<F>(target: &Path, mut nonce: F) -> io::Result<PathBuf>
where
    F: FnMut() -> u128,
{
    let file_name = target
        .file_name()
        .and_then(|name| name.to_str())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "path has no file name"))?;
    for _ in 0..100 {
        let candidate = target.with_file_name(format!(".{file_name}.generation-{:032x}", nonce()));
        match fs::symlink_metadata(&candidate) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(candidate),
            Ok(_) => {}
            Err(error) => return Err(error),
        }
    }
    Err(io::Error::new(
        io::ErrorKind::AlreadyExists,
        "could not allocate a unique generation name",
    ))
}

/// Resolve a logical publication slot to its immutable active generation.
/// A missing pointer denotes the legacy direct-directory representation.
pub(crate) fn resolve_published_dir(target: &Path) -> io::Result<PathBuf> {
    resolve_published_dir_with(target, read_pointer)
}

/// An immutable published directory held under a cross-process generation
/// lease. Legacy direct directories are never generation-collected and carry
/// no generation lease.
#[derive(Debug)]
pub(crate) struct PinnedDir {
    path: PathBuf,
    lease: Option<GenerationLease>,
}

impl PinnedDir {
    pub(crate) fn legacy(path: PathBuf) -> Self {
        Self { path, lease: None }
    }

    pub(crate) fn path(&self) -> &Path {
        &self.path
    }

    pub(crate) fn canonicalize(mut self) -> io::Result<Self> {
        self.path = self.path.canonicalize()?;
        Ok(self)
    }

    pub(crate) fn is_generation(&self) -> bool {
        self.lease.is_some()
    }
}

#[derive(Debug)]
struct GenerationLease {
    lock: Option<FileLock>,
}

impl Drop for GenerationLease {
    fn drop(&mut self) {
        if let Some(mut lock) = self.lock.take() {
            lock.unlock();
        }
    }
}

/// Pin the active immutable generation while holding the slot lock across the
/// pointer read and lease acquisition.
pub(crate) fn pin_published_dir(target: &Path) -> io::Result<PinnedDir> {
    let pointer = pointer_path_for(target)?;
    match fs::symlink_metadata(&pointer) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            validate_generation_directory(target)?;
            return Ok(PinnedDir::legacy(target.to_path_buf()));
        }
        Err(error) => return Err(error),
        Ok(metadata) if metadata.file_type().is_symlink() || !metadata.is_file() => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "published package pointer is not a regular file: {}",
                    pointer.display()
                ),
            ));
        }
        Ok(_) => {}
    }

    let _slot_lock = lock_slot_existing(target, LockMode::Shared, false)?
        .expect("a blocking lock acquisition always returns a guard");
    let path = resolve_published_dir(target)?;
    validate_generation_directory(&path)?;
    let lease_path = generation_lease_path_for(&path)?;
    let lock = lock_file_existing(&lease_path, LockMode::Shared, false)?
        .expect("a blocking lock acquisition always returns a guard");
    validate_generation_directory(&path)?;
    Ok(PinnedDir {
        path,
        lease: Some(GenerationLease { lock: Some(lock) }),
    })
}

pub(crate) fn pin_published_dir_if_present(target: &Path) -> io::Result<Option<PinnedDir>> {
    let pointer = pointer_path_for(target)?;
    let target_state = fs::symlink_metadata(target);
    let pointer_state = fs::symlink_metadata(&pointer);
    match (target_state, pointer_state) {
        (Err(target_error), Err(pointer_error))
            if target_error.kind() == io::ErrorKind::NotFound
                && pointer_error.kind() == io::ErrorKind::NotFound =>
        {
            Ok(None)
        }
        (Err(error), _) | (_, Err(error)) if error.kind() != io::ErrorKind::NotFound => Err(error),
        _ => pin_published_dir(target).map(Some),
    }
}

fn validate_generation_directory(path: &Path) -> io::Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    if metadata.file_type().is_symlink() || !metadata.is_dir() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!(
                "published package generation is not a directory: {}",
                path.display()
            ),
        ));
    }
    Ok(())
}

#[cfg(not(windows))]
fn read_pointer(path: &Path) -> io::Result<String> {
    fs::read_to_string(path)
}

#[cfg(windows)]
fn read_pointer(path: &Path) -> io::Result<String> {
    use std::io::Read as _;

    let mut file = open_pointer_file(path)?;
    let mut pointer = String::new();
    file.read_to_string(&mut pointer)?;
    Ok(pointer)
}

#[cfg(windows)]
fn open_pointer_file(path: &Path) -> io::Result<File> {
    use std::os::windows::fs::OpenOptionsExt as _;

    let mut options = OpenOptions::new();
    options.read(true).share_mode(windows_pointer_share_mode());
    options.open(path)
}

#[cfg(windows)]
fn windows_pointer_share_mode() -> u32 {
    use windows_sys::Win32::Storage::FileSystem::{
        FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE,
    };

    FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE
}

fn resolve_published_dir_with<F>(target: &Path, read_pointer: F) -> io::Result<PathBuf>
where
    F: FnOnce(&Path) -> io::Result<String>,
{
    let pointer_path = pointer_path_for(target)?;
    let pointer = match read_pointer(&pointer_path) {
        Ok(pointer) => pointer,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(target.to_path_buf()),
        Err(error) => return Err(error),
    };
    let Some(target_name) = target.file_name().and_then(|name| name.to_str()) else {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "path has no file name",
        ));
    };
    let generation = pointer.trim();
    let expected_prefix = format!(".{target_name}.generation-");
    if is_generation_name(generation, &expected_prefix) {
        Ok(target.with_file_name(generation))
    } else {
        Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "invalid package generation pointer",
        ))
    }
}

fn is_generation_name(name: &str, prefix: &str) -> bool {
    name.strip_prefix(prefix).is_some_and(|nonce| {
        nonce.len() == 32 && nonce.as_bytes().iter().all(u8::is_ascii_hexdigit)
    })
}

#[derive(Debug, Clone, Copy)]
enum LockMode {
    Shared,
    Exclusive,
}

#[derive(Debug)]
pub(crate) struct FileLock {
    file: Option<File>,
}

impl FileLock {
    fn unlock(&mut self) {
        if let Some(file) = self.file.take() {
            let _ = file.unlock();
        }
    }
}

impl Drop for FileLock {
    fn drop(&mut self) {
        self.unlock();
    }
}

/// Wait for sole use of `target` among cooperating processes.
pub(crate) fn lock_exclusive(target: &Path) -> io::Result<FileLock> {
    Ok(lock_slot(target, LockMode::Exclusive, false)?
        .expect("a blocking lock acquisition always returns a guard"))
}

fn lock_slot(target: &Path, mode: LockMode, nonblocking: bool) -> io::Result<Option<FileLock>> {
    lock_file(&slot_lock_path_for(target)?, mode, nonblocking)
}

fn lock_slot_existing(
    target: &Path,
    mode: LockMode,
    nonblocking: bool,
) -> io::Result<Option<FileLock>> {
    lock_file_existing(&slot_lock_path_for(target)?, mode, nonblocking)
}

fn lock_file(path: &Path, mode: LockMode, nonblocking: bool) -> io::Result<Option<FileLock>> {
    lock_file_with_create(path, mode, nonblocking, true)
}

fn lock_file_existing(
    path: &Path,
    mode: LockMode,
    nonblocking: bool,
) -> io::Result<Option<FileLock>> {
    lock_file_with_create(path, mode, nonblocking, false)
}

fn lock_file_with_create(
    path: &Path,
    mode: LockMode,
    nonblocking: bool,
    create: bool,
) -> io::Result<Option<FileLock>> {
    if let Some(parent) = path.parent() {
        if create {
            fs::create_dir_all(parent)?;
        }
    }
    if let Ok(metadata) = fs::symlink_metadata(path) {
        if metadata.file_type().is_symlink() || !metadata.is_file() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!("lock path is not a regular file: {}", path.display()),
            ));
        }
    }
    let file = OpenOptions::new()
        .read(true)
        .write(true)
        .create(create)
        .truncate(false)
        .open(path)?;
    if !file.metadata()?.is_file() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("lock path is not a regular file: {}", path.display()),
        ));
    }
    if lock_file_handle(&file, mode, nonblocking)? {
        Ok(Some(FileLock { file: Some(file) }))
    } else {
        Ok(None)
    }
}

fn lock_file_handle(file: &File, mode: LockMode, nonblocking: bool) -> io::Result<bool> {
    if nonblocking {
        loop {
            let result = match mode {
                LockMode::Shared => file.try_lock_shared(),
                LockMode::Exclusive => file.try_lock(),
            };
            match result {
                Ok(()) => return Ok(true),
                Err(std::fs::TryLockError::WouldBlock) => return Ok(false),
                Err(std::fs::TryLockError::Error(error))
                    if error.kind() == io::ErrorKind::Interrupted => {}
                Err(std::fs::TryLockError::Error(error)) => return Err(error),
            }
        }
    }

    loop {
        let result = match mode {
            LockMode::Shared => file.lock_shared(),
            LockMode::Exclusive => file.lock(),
        };
        match result {
            Ok(()) => return Ok(true),
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
}

#[derive(Debug)]
struct GenerationCandidate {
    path: PathBuf,
    modified: SystemTime,
    name: String,
}

/// Collect only generations beyond the bounded recent-history allowance.
/// Every uncertainty is handled by retaining the affected generation.
fn cleanup_generations_locked(target: &Path) {
    let Ok(active) = resolve_published_dir(target) else {
        return;
    };
    if active == target {
        return;
    }
    let Some(parent) = target.parent() else {
        return;
    };
    let Some(target_name) = target.file_name().and_then(|name| name.to_str()) else {
        return;
    };
    let prefix = format!(".{target_name}.generation-");
    let Ok(entries) = fs::read_dir(parent) else {
        return;
    };
    let mut candidates = Vec::new();
    for entry in entries {
        let Ok(entry) = entry else {
            return;
        };
        let Some(name) = entry.file_name().to_str().map(str::to_owned) else {
            continue;
        };
        if !is_generation_name(&name, &prefix) {
            continue;
        }
        let Ok(file_type) = entry.file_type() else {
            continue;
        };
        if !file_type.is_dir() {
            continue;
        }
        let path = entry.path();
        if path == active {
            continue;
        }
        let Ok(modified) = entry.metadata().and_then(|metadata| metadata.modified()) else {
            continue;
        };
        candidates.push(GenerationCandidate {
            path,
            modified,
            name,
        });
    }
    candidates.sort_by(|left, right| {
        right
            .modified
            .cmp(&left.modified)
            .then_with(|| right.name.cmp(&left.name))
    });

    for candidate in candidates.into_iter().skip(RETAINED_SUPERSEDED_GENERATIONS) {
        let Ok(lease_path) = generation_lease_path_for(&candidate.path) else {
            continue;
        };
        let Ok(Some(collector_lease)) = lock_file_existing(&lease_path, LockMode::Exclusive, true)
        else {
            continue;
        };
        let Ok(current) = resolve_published_dir(target) else {
            continue;
        };
        if current == candidate.path {
            continue;
        }
        let Ok(metadata) = fs::symlink_metadata(&candidate.path) else {
            continue;
        };
        if !metadata.is_dir() || metadata.file_type().is_symlink() {
            continue;
        }
        if fs::remove_dir_all(&candidate.path).is_ok() {
            drop(collector_lease);
            let _ = fs::remove_file(lease_path);
        }
    }
}

#[cfg(not(windows))]
fn replace_file(source: &Path, target: &Path) -> io::Result<()> {
    // POSIX rename atomically replaces an existing directory entry.
    fs::rename(source, target)
}

#[cfg(any(test, windows))]
const WINDOWS_REPLACE_MAX_ATTEMPTS: usize = 8;

#[cfg(all(test, windows))]
use windows_sys::Win32::Foundation::ERROR_ACCESS_DENIED;
#[cfg(windows)]
use windows_sys::Win32::Foundation::{
    ERROR_FILE_NOT_FOUND, ERROR_LOCK_VIOLATION, ERROR_SHARING_VIOLATION,
};

#[cfg(all(test, not(windows)))]
const ERROR_ACCESS_DENIED: u32 = 5;
#[cfg(all(test, not(windows)))]
const ERROR_LOCK_VIOLATION: u32 = 33;
#[cfg(all(test, not(windows)))]
const ERROR_SHARING_VIOLATION: u32 = 32;

#[cfg(any(test, windows))]
fn is_windows_replace_contention(error: &io::Error) -> bool {
    matches!(
        error.raw_os_error(),
        Some(code)
            if code == ERROR_SHARING_VIOLATION.cast_signed()
                || code == ERROR_LOCK_VIOLATION.cast_signed()
    )
}

#[cfg(any(test, windows))]
fn retry_windows_replace_with<F, W>(mut replace: F, mut wait: W) -> io::Result<()>
where
    F: FnMut() -> io::Result<()>,
    W: FnMut(usize),
{
    let mut original_error = None;
    for attempt in 0..WINDOWS_REPLACE_MAX_ATTEMPTS {
        match replace() {
            Ok(()) => return Ok(()),
            Err(error) if is_windows_replace_contention(&error) => {
                if original_error.is_none() {
                    original_error = Some(error);
                }
                if attempt + 1 == WINDOWS_REPLACE_MAX_ATTEMPTS {
                    return Err(original_error.expect("a contention error was retained"));
                }
                wait(attempt);
            }
            Err(error) => return Err(error),
        }
    }
    unreachable!("the finite replacement loop always returns")
}

/// `path` as a NUL-terminated `\\?\` path. The standard library spells long
/// paths this way itself; a direct Win32 call without it stops at 260 characters.
#[cfg(windows)]
fn verbatim_wide(path: &Path) -> io::Result<Vec<u16>> {
    use std::os::windows::ffi::OsStrExt as _;
    use std::path::{Component, Prefix};

    let absolute = std::path::absolute(path)?;
    let wide = absolute.as_os_str().encode_wide();
    let (prefix, skipped) = match absolute.components().next() {
        Some(Component::Prefix(prefix)) => match prefix.kind() {
            Prefix::Disk(_) => (r"\\?\", 0),
            Prefix::UNC(..) => (r"\\?\UNC", 1),
            _ => ("", 0),
        },
        _ => ("", 0),
    };
    let result: Vec<u16> = prefix.encode_utf16().chain(wide.skip(skipped)).collect();
    if result.contains(&0) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "path contains NUL byte",
        ));
    }
    let mut terminated = result;
    terminated.push(0);
    Ok(terminated)
}

#[cfg(windows)]
pub(crate) use windows_security::open_secret_file as open_secret_file_windows;
#[cfg(all(test, windows))]
pub(crate) use windows_security::verify_owner_only_dacl;

#[cfg(windows)]
mod windows_security {
    use super::{io, verbatim_wide, File, Path};
    use std::ffi::c_void;
    use std::io::Read as _;
    use std::os::windows::fs::MetadataExt as _;
    use std::os::windows::io::{AsRawHandle as _, FromRawHandle as _};
    use std::ptr;
    use windows_sys::Win32::Foundation::{CloseHandle, LocalFree, HANDLE, INVALID_HANDLE_VALUE};
    use windows_sys::Win32::Security::Authorization::{
        ConvertSidToStringSidW, ConvertStringSecurityDescriptorToSecurityDescriptorW,
        GetSecurityInfo, SDDL_REVISION_1, SE_FILE_OBJECT,
    };
    use windows_sys::Win32::Security::{
        EqualSid, GetAce, GetSecurityDescriptorControl, GetTokenInformation, IsWellKnownSid,
        TokenUser, WinBuiltinAdministratorsSid, WinCreatorOwnerRightsSid, ACCESS_ALLOWED_ACE, ACL,
        DACL_SECURITY_INFORMATION, OWNER_SECURITY_INFORMATION, SECURITY_ATTRIBUTES,
        SE_DACL_PROTECTED, TOKEN_QUERY, TOKEN_USER,
    };
    use windows_sys::Win32::Storage::FileSystem::{
        CreateFileW, GetFileType, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, FILE_ATTRIBUTE_REPARSE_POINT,
        FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT, FILE_GENERIC_READ,
        FILE_GENERIC_WRITE, FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE, FILE_TYPE_DISK,
        OPEN_EXISTING,
    };
    use windows_sys::Win32::System::Threading::{GetCurrentProcess, OpenProcessToken};

    struct Local(*mut c_void);
    impl Drop for Local {
        fn drop(&mut self) {
            if !self.0.is_null() {
                // SAFETY: owned allocation returned by the Windows security API.
                unsafe { LocalFree(self.0) };
            }
        }
    }

    struct Token(HANDLE);
    impl Drop for Token {
        fn drop(&mut self) {
            // SAFETY: this token is owned and has not been transferred.
            unsafe { CloseHandle(self.0) };
        }
    }

    struct CurrentUser(Vec<usize>);
    impl CurrentUser {
        fn query() -> io::Result<Self> {
            let mut token = ptr::null_mut();
            // SAFETY: writable output and a valid process pseudo-handle.
            if unsafe { OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &raw mut token) } == 0 {
                return Err(io::Error::last_os_error());
            }
            let token = Token(token);

            let mut length = 0;
            // SAFETY: null buffer requests the required buffer size.
            unsafe { GetTokenInformation(token.0, TokenUser, ptr::null_mut(), 0, &raw mut length) };
            if length == 0 {
                return Err(io::Error::last_os_error());
            }
            let mut buffer = vec![0_usize; (length as usize).div_ceil(size_of::<usize>())];
            // SAFETY: the aligned buffer has at least `length` writable bytes.
            if unsafe {
                GetTokenInformation(
                    token.0,
                    TokenUser,
                    buffer.as_mut_ptr().cast(),
                    length,
                    &raw mut length,
                )
            } == 0
            {
                return Err(io::Error::last_os_error());
            }
            Ok(Self(buffer))
        }

        fn sid(&self) -> *mut c_void {
            // SAFETY: GetTokenInformation initialized this aligned TOKEN_USER buffer.
            unsafe { (*self.0.as_ptr().cast::<TOKEN_USER>()).User.Sid }
        }

        /// # Safety
        /// `owner` must be null or point to a live, valid SID.
        unsafe fn matches_owner(&self, owner: *mut c_void) -> bool {
            // SAFETY: null is short-circuited and both SIDs are live.
            !owner.is_null() && unsafe { EqualSid(owner, self.sid()) } != 0
        }

        fn security_descriptor(&self) -> io::Result<Local> {
            let mut encoded = ptr::null_mut();
            // SAFETY: the SID lives in this user's initialized buffer.
            if unsafe { ConvertSidToStringSidW(self.sid(), &raw mut encoded) } == 0 {
                return Err(io::Error::last_os_error());
            }
            let encoded = Local(encoded.cast());
            let chars = encoded.0.cast::<u16>();
            let mut length = 0;
            // SAFETY: Windows returns a NUL-terminated UTF-16 SID string.
            unsafe {
                while *chars.add(length) != 0 {
                    length += 1;
                }
            }
            // SAFETY: the scan above stopped at the string's NUL terminator.
            let sid = String::from_utf16(unsafe { std::slice::from_raw_parts(chars, length) })
                .map_err(|_| {
                    io::Error::new(io::ErrorKind::InvalidData, "invalid current-user SID")
                })?;
            let sddl: Vec<u16> = format!("O:{sid}D:P(A;;FA;;;{sid})")
                .encode_utf16()
                .chain([0])
                .collect();
            let mut descriptor = ptr::null_mut();
            // SAFETY: SDDL is NUL-terminated and the output slot is writable.
            if unsafe {
                ConvertStringSecurityDescriptorToSecurityDescriptorW(
                    sddl.as_ptr(),
                    SDDL_REVISION_1,
                    &raw mut descriptor,
                    ptr::null_mut(),
                )
            } == 0
            {
                return Err(io::Error::last_os_error());
            }
            Ok(Local(descriptor))
        }
    }

    pub(super) fn create_restricted_temp_file(path: &Path) -> io::Result<File> {
        let descriptor = CurrentUser::query()?.security_descriptor()?;
        let attributes = SECURITY_ATTRIBUTES {
            nLength: u32::try_from(size_of::<SECURITY_ATTRIBUTES>()).unwrap_or(u32::MAX),
            lpSecurityDescriptor: descriptor.0,
            bInheritHandle: 0,
        };
        let path_wide = verbatim_wide(path)?;
        // SAFETY: path and descriptor stay alive through CreateFileW; handle inheritance is off.
        let handle = unsafe {
            CreateFileW(
                path_wide.as_ptr(),
                FILE_GENERIC_WRITE,
                FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                &raw const attributes,
                CREATE_NEW,
                FILE_ATTRIBUTE_NORMAL | FILE_FLAG_OPEN_REPARSE_POINT,
                ptr::null_mut(),
            )
        };
        if handle == INVALID_HANDLE_VALUE {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: the newly created handle is uniquely owned by `File`.
        Ok(unsafe { File::from_raw_handle(handle) })
    }

    /// Open a secret file for reading, refusing links and anything else that is
    /// not a regular file.
    fn open_regular_file(path: &Path) -> io::Result<File> {
        let path_wide = verbatim_wide(path)?;
        // SAFETY: path is NUL-terminated and stays alive for CreateFileW.
        let handle = unsafe {
            CreateFileW(
                path_wide.as_ptr(),
                FILE_GENERIC_READ,
                FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                ptr::null(),
                OPEN_EXISTING,
                FILE_ATTRIBUTE_NORMAL | FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS,
                ptr::null_mut(),
            )
        };
        if handle == INVALID_HANDLE_VALUE {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: the newly opened handle is uniquely owned by `File`.
        let file = unsafe { File::from_raw_handle(handle) };

        // SAFETY: `file` owns this live handle.
        if unsafe { GetFileType(file.as_raw_handle()) } != FILE_TYPE_DISK {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!("secret file `{}` is not a disk file", path.display()),
            ));
        }
        let metadata = file.metadata()?;
        if !metadata.is_file() || metadata.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "secret file `{}` is a link or not a regular file; put the file itself there",
                    path.display()
                ),
            ));
        }

        Ok(file)
    }

    pub(crate) fn open_secret_file(path: &Path, strict_mode: bool) -> io::Result<File> {
        let file = open_regular_file(path)?;
        let Err(reason) = verify_owner_only_dacl(&file) else {
            return Ok(file);
        };
        let error = match restrict_to_current_user(file, path) {
            Ok(file) => return Ok(file),
            Err(error) => error,
        };
        let problem = format!(
            "secret file `{}` {reason}, and Hew could not restrict it: {error}",
            path.display()
        );
        if strict_mode {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                format!("{problem}; make your account its only reader"),
            ));
        }
        eprintln!("warning: {problem}");
        open_regular_file(path)
    }

    /// Replace a secret file that the current user owns, and others may read,
    /// with a copy that only they can read, and open that. An elevated process
    /// gives its files to the Administrators group instead of the user.
    ///
    /// Windows does not replace a file that is open, so this closes `file`.
    fn restrict_to_current_user(mut file: File, path: &Path) -> io::Result<File> {
        let mut owner = ptr::null_mut();
        let mut descriptor = ptr::null_mut();
        // SAFETY: `file` holds a live handle and both output pointers are writable.
        let status = unsafe {
            GetSecurityInfo(
                file.as_raw_handle(),
                SE_FILE_OBJECT,
                OWNER_SECURITY_INFORMATION,
                &raw mut owner,
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
                &raw mut descriptor,
            )
        };
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        let _descriptor = Local(descriptor);
        // SAFETY: the live descriptor holds any owner SID it returned.
        let trusted = unsafe {
            CurrentUser::query()?.matches_owner(owner)
                || !owner.is_null() && IsWellKnownSid(owner, WinBuiltinAdministratorsSid) != 0
        };
        if !trusted {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "another account owns it",
            ));
        }
        let mut contents = Vec::new();
        let read = file.read_to_end(&mut contents);
        drop(file);
        let copied = read.and_then(|_| super::write_atomic(path, &contents, 0o600));
        crate::signing::zeroize_bytes(&mut contents);
        copied?;
        let restricted = open_regular_file(path)?;
        verify_owner_only_dacl(&restricted)?;
        eprintln!(
            "note: `{}` could be read by other accounts; it is now restricted to yours",
            path.display()
        );
        Ok(restricted)
    }

    pub(crate) fn verify_owner_only_dacl(file: &File) -> io::Result<()> {
        let user = CurrentUser::query()?;
        let mut owner = ptr::null_mut();
        let mut dacl: *mut ACL = ptr::null_mut();
        let mut descriptor = ptr::null_mut();
        // SAFETY: `file` holds a live handle and all output pointers are writable.
        let status = unsafe {
            GetSecurityInfo(
                file.as_raw_handle(),
                SE_FILE_OBJECT,
                OWNER_SECURITY_INFORMATION | DACL_SECURITY_INFORMATION,
                &raw mut owner,
                ptr::null_mut(),
                &raw mut dacl,
                ptr::null_mut(),
                &raw mut descriptor,
            )
        };
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        let descriptor = Local(descriptor);
        let mut control = 0;
        let mut revision = 0;
        // SAFETY: `descriptor` owns any SID returned by GetSecurityInfo.
        let current_owner = unsafe { user.matches_owner(owner) };
        // SAFETY: `descriptor` is live and both control outputs are writable.
        let has_control = unsafe {
            GetSecurityDescriptorControl(descriptor.0, &raw mut control, &raw mut revision)
        } != 0;
        if !current_owner || dacl.is_null() || !has_control || control & SE_DACL_PROTECTED == 0 {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "requires a protected current-user-only DACL",
            ));
        }
        // SAFETY: GetSecurityInfo returned the valid ACL inside `descriptor`.
        for index in 0..unsafe { (*dacl).AceCount } {
            let mut ace = ptr::null_mut();
            // SAFETY: `index` is strictly below `(*dacl).AceCount`.
            if unsafe { GetAce(dacl, u32::from(index), &raw mut ace) } == 0 {
                return Err(io::Error::last_os_error());
            }
            let allowed = ace.cast::<ACCESS_ALLOWED_ACE>();
            // SAFETY: every ACE begins with ACE_HEADER; type 0 is ACCESS_ALLOWED_ACE.
            if unsafe { (*allowed).Header.AceType } != 0 {
                return Err(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    "has an unsupported DACL access entry",
                ));
            }
            // SAFETY: the OS validated the ACE; `SidStart` starts its inline SID.
            let sid = unsafe { (&raw const (*allowed).SidStart).cast_mut().cast() };
            // SAFETY: both SIDs live in the OS-supplied descriptor.
            let matches_owner = unsafe { EqualSid(sid, owner) } != 0;
            // SAFETY: the SID is initialized within the OS-supplied ACE.
            let owner_rights = unsafe { IsWellKnownSid(sid, WinCreatorOwnerRightsSid) } != 0;
            if !matches_owner && !owner_rights {
                return Err(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    "DACL grants access beyond the current user",
                ));
            }
        }
        Ok(())
    }
}

#[cfg(windows)]
fn replace_file(source: &Path, target: &Path, preserve_source_dacl: bool) -> io::Result<()> {
    let source_wide = verbatim_wide(source)?;
    let target_wide = verbatim_wide(target)?;
    retry_windows_replace_with(
        || {
            if preserve_source_dacl {
                move_replace_file_once(&source_wide, &target_wide)
            } else {
                replace_file_once(&source_wide, &target_wide)
            }
        },
        |attempt| std::thread::sleep(std::time::Duration::from_millis(1_u64 << attempt)),
    )
}

#[cfg(windows)]
fn move_replace_file_once(source: &[u16], target: &[u16]) -> io::Result<()> {
    use windows_sys::Win32::Storage::FileSystem::{
        MoveFileExW, MOVEFILE_REPLACE_EXISTING, MOVEFILE_WRITE_THROUGH,
    };

    // MoveFileExW retains the source file's protected DACL instead of copying
    // an existing target's potentially loose DACL (which ReplaceFileW would do).
    // SAFETY: both strings are NUL-terminated and remain alive for the call.
    let result = unsafe {
        MoveFileExW(
            source.as_ptr(),
            target.as_ptr(),
            MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH,
        )
    };
    if result != 0 {
        Ok(())
    } else {
        Err(io::Error::last_os_error())
    }
}

#[cfg(windows)]
fn replace_file_once(source: &[u16], target: &[u16]) -> io::Result<()> {
    use windows_sys::Win32::Storage::FileSystem::{
        MoveFileExW, ReplaceFileW, MOVEFILE_REPLACE_EXISTING, MOVEFILE_WRITE_THROUGH,
        REPLACEFILE_WRITE_THROUGH,
    };

    // SAFETY: both strings are NUL-terminated and remain alive for the call;
    // no backup or metadata exclusion buffers are supplied.
    let result = unsafe {
        ReplaceFileW(
            target.as_ptr(),
            source.as_ptr(),
            std::ptr::null(),
            REPLACEFILE_WRITE_THROUGH,
            std::ptr::null(),
            std::ptr::null(),
        )
    };
    if result != 0 {
        return Ok(());
    }

    let error = io::Error::last_os_error();
    if error.raw_os_error() != Some(ERROR_FILE_NOT_FOUND.cast_signed()) {
        return Err(error);
    }

    // ReplaceFileW requires an existing target. MoveFileExW provides the same
    // write-through atomic rename when the target disappeared or never existed.
    // SAFETY: both strings are NUL-terminated and remain alive for the call.
    let result = unsafe {
        MoveFileExW(
            source.as_ptr(),
            target.as_ptr(),
            MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH,
        )
    };
    if result != 0 {
        Ok(())
    } else {
        Err(io::Error::last_os_error())
    }
}

/// Remove `path` without following it: a link goes and its target stays.
///
/// A Windows directory junction or directory symlink is an empty directory
/// to the filesystem, so it is removed with `remove_dir`; `remove_file`
/// refuses it.
///
/// # Errors
///
/// Returns the error of reading or removing `path`.
pub fn remove_entry(path: &Path) -> io::Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    let file_type = metadata.file_type();
    #[cfg(windows)]
    {
        use std::os::windows::fs::FileTypeExt as _;
        if file_type.is_symlink_dir() {
            return fs::remove_dir(path);
        }
    }
    if file_type.is_dir() {
        fs::remove_dir_all(path)
    } else {
        fs::remove_file(path)
    }
}

/// Create `link` as a link to the directory `target`: a symbolic link on
/// Unix and a directory junction on Windows, which needs no privilege.
/// Either way `fs::canonicalize` resolves `link` to `target`, so the
/// module loader sees one package, not two.
///
/// # Errors
///
/// On Windows a junction can only join two local volumes that support
/// reparse points. A `target` or `link` on a network share is refused with
/// `ErrorKind::Unsupported` before anything is created, and so is a link on
/// a volume, such as FAT or exFAT, that cannot hold a junction.
pub fn create_dir_link(target: &Path, link: &Path) -> io::Result<()> {
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(target, link)
    }
    #[cfg(windows)]
    {
        create_junction(target, link)
    }
    #[cfg(not(any(unix, windows)))]
    {
        let _ = (target, link);
        Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "directory links are not supported on this platform",
        ))
    }
}

/// The drive-letter form (`D:\dir`) of the canonical `path`, or an
/// `Unsupported` error for a path on a network share or in a device
/// namespace. The written form is checked first, so a share is refused
/// without being contacted; the canonical form is checked again because a
/// mapped network drive only shows its share there.
#[cfg(windows)]
fn local_drive_path(path: &Path) -> io::Result<PathBuf> {
    use std::os::windows::ffi::{OsStrExt as _, OsStringExt as _};
    use std::path::{Component, Prefix};

    fn prefix(path: &Path) -> Option<Prefix<'_>> {
        match path.components().next() {
            Some(Component::Prefix(prefix)) => Some(prefix.kind()),
            _ => None,
        }
    }
    let refuse = || {
        io::Error::new(
            io::ErrorKind::Unsupported,
            format!(
                "{} is not on a local drive; a directory junction can only link local volumes",
                path.display()
            ),
        )
    };
    if !matches!(
        prefix(path),
        None | Some(Prefix::Disk(_) | Prefix::VerbatimDisk(_))
    ) {
        return Err(refuse());
    }
    let canonical = fs::canonicalize(path)?;
    if !matches!(prefix(&canonical), Some(Prefix::VerbatimDisk(_))) {
        return Err(refuse());
    }
    // Drop the verbatim `\\?\` the canonical form starts with.
    let wide: Vec<u16> = canonical.as_os_str().encode_wide().skip(4).collect();
    Ok(PathBuf::from(std::ffi::OsString::from_wide(&wide)))
}

#[cfg(windows)]
fn create_junction(target: &Path, link: &Path) -> io::Result<()> {
    use std::os::windows::ffi::OsStrExt as _;
    use std::os::windows::fs::OpenOptionsExt as _;
    use std::os::windows::io::AsRawHandle as _;
    use windows_sys::Win32::Foundation::{ERROR_INVALID_FUNCTION, ERROR_NOT_SUPPORTED};
    use windows_sys::Win32::Storage::FileSystem::{
        FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT,
    };
    use windows_sys::Win32::System::Ioctl::FSCTL_SET_REPARSE_POINT;
    use windows_sys::Win32::System::SystemServices::IO_REPARSE_TAG_MOUNT_POINT;
    use windows_sys::Win32::System::IO::DeviceIoControl;

    let target = local_drive_path(target)?;
    let parent = link.parent().ok_or_else(|| {
        io::Error::new(io::ErrorKind::InvalidInput, "link has no parent directory")
    })?;
    local_drive_path(parent)?;

    // REPARSE_DATA_BUFFER's mount-point form: tag, data length, reserved,
    // then the offsets and byte lengths of the NT substitute name and the
    // printed name, each stored NUL-terminated after the header.
    let print: Vec<u16> = target.as_os_str().encode_wide().collect();
    let substitute: Vec<u16> = r"\??\"
        .encode_utf16()
        .chain(print.iter().copied())
        .collect();
    let byte_len = |units: usize| {
        u16::try_from(units * 2)
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidInput, "junction target is too long"))
    };
    let substitute_len = byte_len(substitute.len())?;
    let print_offset = byte_len(substitute.len() + 1)?;
    let print_len = byte_len(print.len())?;
    let data_len = byte_len(4 + substitute.len() + 1 + print.len() + 1)?;
    let mut buffer = Vec::with_capacity(8 + usize::from(data_len));
    buffer.extend(IO_REPARSE_TAG_MOUNT_POINT.to_le_bytes());
    for field in [data_len, 0, 0, substitute_len, print_offset, print_len] {
        buffer.extend(field.to_le_bytes());
    }
    for unit in substitute.iter().chain([&0]).chain(&print).chain([&0]) {
        buffer.extend(unit.to_le_bytes());
    }
    let buffer_len = u32::try_from(buffer.len()).expect("bounded by the u16 lengths above");

    fs::create_dir(link)?;
    let set = (|| {
        let directory = OpenOptions::new()
            .write(true)
            .custom_flags(FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS)
            .open(link)?;
        let mut returned = 0_u32;
        // SAFETY: the handle is an open directory owned by `directory` for
        // the call; the input buffer is a complete mount-point reparse
        // buffer of `buffer_len` bytes and no output buffer is passed.
        let ok = unsafe {
            DeviceIoControl(
                directory.as_raw_handle(),
                FSCTL_SET_REPARSE_POINT,
                buffer.as_ptr().cast(),
                buffer_len,
                std::ptr::null_mut(),
                0,
                &raw mut returned,
                std::ptr::null_mut(),
            )
        };
        if ok == 0 {
            Err(io::Error::last_os_error())
        } else {
            Ok(())
        }
    })();
    if let Err(error) = set {
        let _ = fs::remove_dir(link);
        // A volume without reparse points refuses the control code itself.
        let unsupported = [ERROR_INVALID_FUNCTION, ERROR_NOT_SUPPORTED]
            .into_iter()
            .any(|code| error.raw_os_error() == i32::try_from(code).ok());
        return Err(io::Error::new(
            if unsupported {
                io::ErrorKind::Unsupported
            } else {
                error.kind()
            },
            format!(
                "cannot create a directory junction at {} to {}: {error}",
                link.display(),
                target.display()
            ),
        ));
    }
    Ok(())
}

#[cfg_attr(
    not(unix),
    allow(
        clippy::unnecessary_wraps,
        reason = "only Unix syncs the parent directory"
    )
)]
fn sync_parent_dir(path: &Path) -> io::Result<()> {
    #[cfg(unix)]
    {
        if let Some(parent) = path.parent() {
            File::open(parent)?.sync_all()?;
        }
    }
    #[cfg(not(unix))]
    {
        // On Windows, directories cannot be opened with `File::open` for
        // `sync_all` — that requires CreateFile with FILE_FLAG_BACKUP_SEMANTICS,
        // which is not exposed by std. `fs::rename` is already atomic on
        // Windows; parent-dir durability requires a Windows-specific path
        // that's out of scope here.
        let _ = path;
    }
    Ok(())
}

#[cfg(test)]
pub fn simulate_interrupted_atomic_write(path: &Path, content: &[u8], mode: u32) -> PathBuf {
    let mut temp_path = None;
    let result = write_atomic_with_hook(path, content, mode, |temp| {
        temp_path = Some(temp.to_path_buf());
        Err(io::Error::other("simulated crash before rename"))
    });
    assert!(result.is_err());
    temp_path.expect("temp path should be captured before interruption")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn generation_dirs(target: &Path) -> Vec<PathBuf> {
        let parent = target.parent().unwrap();
        let prefix = format!(
            ".{}.generation-",
            target.file_name().unwrap().to_string_lossy()
        );
        fs::read_dir(parent)
            .unwrap()
            .map(Result::unwrap)
            .filter(|entry| {
                entry.file_name().to_string_lossy().starts_with(&prefix)
                    && entry.file_type().unwrap().is_dir()
            })
            .map(|entry| entry.path())
            .collect()
    }

    fn publish_state(target: &Path, state: &str) -> PathBuf {
        let staged = StagedDir::new(target).unwrap();
        fs::write(staged.path().join("state"), state).unwrap();
        staged.publish(target).unwrap()
    }

    /// Publish `state` and stamp its generation with `age` seconds past a
    /// fixed epoch, so collection orders generations by publication order
    /// instead of by filesystem timestamp granularity.
    fn publish_state_aged(target: &Path, state: &str, age: u64) -> PathBuf {
        let generation = publish_state(target, state);
        let stamp =
            std::time::SystemTime::UNIX_EPOCH + std::time::Duration::from_secs(1_000_000 + age);
        #[cfg(unix)]
        let dir = fs::File::open(&generation).unwrap();
        #[cfg(windows)]
        let dir = {
            use std::os::windows::fs::OpenOptionsExt;
            // FILE_FLAG_BACKUP_SEMANTICS opens a directory handle.
            fs::OpenOptions::new()
                .write(true)
                .custom_flags(0x0200_0000)
                .open(&generation)
                .unwrap()
        };
        dir.set_modified(stamp).unwrap();
        generation
    }

    #[test]
    fn write_atomic_replaces_a_file_at_a_long_path() {
        let root = tempfile::tempdir().unwrap();
        let mut path = root.path().to_path_buf();
        while path.as_os_str().len() < 300 {
            path.push("a".repeat(60));
        }
        path.push("archive");
        for content in ["first", "second"] {
            write_atomic(&path, content.as_bytes(), 0o644).unwrap();
            assert_eq!(fs::read_to_string(&path).unwrap(), content);
        }
    }

    #[test]
    fn interrupted_atomic_write_keeps_original_target() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("credentials.toml");
        fs::write(&path, "old-token").unwrap();

        let temp_path = simulate_interrupted_atomic_write(&path, b"new-token", 0o600);

        assert_eq!(fs::read_to_string(&path).unwrap(), "old-token");
        assert_eq!(fs::read_to_string(&temp_path).unwrap(), "new-token");
    }

    #[test]
    fn staged_directory_publication_never_exposes_partial_tree() {
        use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
        use std::sync::{mpsc, Arc};
        use std::time::Duration;

        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        fs::create_dir(&target).unwrap();
        fs::write(target.join("state"), "old").unwrap();

        let stop = Arc::new(AtomicBool::new(false));
        let saw_partial = Arc::new(AtomicBool::new(false));
        let reads = Arc::new(AtomicUsize::new(0));
        let (started_tx, started_rx) = mpsc::sync_channel(0);
        let reader_stop = Arc::clone(&stop);
        let reader_partial = Arc::clone(&saw_partial);
        let reader_reads = Arc::clone(&reads);
        let reader_target = target.clone();
        let reader = std::thread::spawn(move || {
            let mut first_read = true;
            while !reader_stop.load(Ordering::Relaxed) {
                // Read through the same pinning authority used by package
                // consumers.  Resolving the pointer alone neither serializes
                // with pointer replacement nor leases the returned generation:
                // Windows may report the former race as a sharing violation,
                // and a collector may retire the generation before `state` is
                // opened.  The pin couples the slot lock and generation lease
                // for the entire tree read.
                let active = pin_published_dir(&reader_target).unwrap();
                if !matches!(
                    fs::read_to_string(active.path().join("state")).as_deref(),
                    Ok("old" | "new")
                ) {
                    reader_partial.store(true, Ordering::Relaxed);
                    break;
                }
                reader_reads.fetch_add(1, Ordering::Relaxed);
                if first_read {
                    started_tx.send(()).unwrap();
                    first_read = false;
                }
                std::thread::yield_now();
            }
        });

        started_rx
            .recv_timeout(Duration::from_secs(5))
            .expect("reader must observe the initial complete publication");
        for index in 0..100 {
            let staged = StagedDir::new(&target).unwrap();
            let state = if index % 2 == 0 { "new" } else { "old" };
            fs::write(staged.path().join("state"), state).unwrap();
            staged.publish(&target).unwrap();
        }
        stop.store(true, Ordering::Relaxed);
        reader.join().unwrap();

        assert!(!saw_partial.load(Ordering::Relaxed));
        assert!(reads.load(Ordering::Relaxed) > 0);
        let active = pin_published_dir(&target).unwrap();
        assert!(matches!(
            fs::read_to_string(active.path().join("state")).as_deref(),
            Ok("old" | "new")
        ));
    }

    #[test]
    fn interrupted_generation_publish_keeps_previous_generation_active() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        fs::create_dir(&target).unwrap();
        fs::write(target.join("state"), "old").unwrap();

        let mut staged = StagedDir::new(&target).unwrap();
        fs::write(staged.path().join("state"), "new").unwrap();
        let error = staged
            .publish_with_hook(&target, || Err(io::Error::other("simulated power loss")))
            .unwrap_err();

        assert_eq!(error.kind(), io::ErrorKind::Other);
        assert_eq!(
            fs::read_to_string(resolve_published_dir(&target).unwrap().join("state")).unwrap(),
            "old"
        );
        assert!(
            generation_dirs(&target).is_empty(),
            "the renamed never-active generation must be reclaimed immediately"
        );
    }

    #[test]
    fn post_commit_failure_retains_potentially_active_generation() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        let mut staged = StagedDir::new(&target).unwrap();
        fs::write(staged.path().join("state"), "committed").unwrap();

        let error = staged
            .publish_with_hooks(
                &target,
                || Ok(()),
                || Err(io::Error::other("simulated parent durability failure")),
            )
            .unwrap_err();

        assert_eq!(error.kind(), io::ErrorKind::Other);
        let active = resolve_published_dir(&target).unwrap();
        assert_eq!(
            fs::read_to_string(active.join("state")).unwrap(),
            "committed"
        );
        assert_eq!(generation_dirs(&target), [active]);
    }

    #[test]
    fn successful_swaps_have_bounded_generation_retention() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");

        for index in 0..12 {
            publish_state(&target, &index.to_string());
        }

        assert!(generation_dirs(&target).len() <= 3);
        assert_eq!(
            fs::read_to_string(resolve_published_dir(&target).unwrap().join("state")).unwrap(),
            "11"
        );
    }

    #[test]
    fn pinned_old_generation_is_collected_by_later_publication() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        let first = publish_state_aged(&target, "first", 0);
        let pinned = pin_published_dir(&target).unwrap();
        assert_eq!(pinned.path(), first);

        for index in 0..6 {
            publish_state_aged(&target, &format!("new-{index}"), index + 1);
        }

        assert_eq!(
            fs::read_to_string(pinned.path().join("state")).unwrap(),
            "first"
        );
        assert!(first.is_dir());
        assert!(generation_dirs(&target).len() > 3);

        drop(pinned);

        assert!(
            first.exists(),
            "releasing a read lease must not trigger collection"
        );
        publish_state_aged(&target, "cleanup-trigger", 7);

        assert!(!first.exists());
        assert!(generation_dirs(&target).len() <= 3);
    }

    #[test]
    fn a_recent_non_current_generation_is_not_deleted_merely_for_being_old() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        let first = publish_state(&target, "first");
        publish_state(&target, "second");

        assert!(first.is_dir());
        assert_eq!(generation_dirs(&target).len(), 2);
    }

    #[test]
    fn os_reader_lock_blocks_nonblocking_collector_lock() {
        let dir = tempfile::tempdir().unwrap();
        let lock_path = dir.path().join("generation.lease");
        let reader = lock_file(&lock_path, LockMode::Shared, false)
            .unwrap()
            .unwrap();

        assert!(
            lock_file(&lock_path, LockMode::Exclusive, true)
                .unwrap()
                .is_none(),
            "an active OS reader lease must exclude collection"
        );
        drop(reader);
        assert!(
            lock_file(&lock_path, LockMode::Exclusive, true)
                .unwrap()
                .is_some(),
            "releasing the reader lease must permit collection"
        );
    }

    #[test]
    fn uncertain_lease_metadata_retains_collection_candidate() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        let retained = publish_state_aged(&target, "retained", 0);
        let lease_path = generation_lease_path_for(&retained).unwrap();
        fs::remove_file(&lease_path).unwrap();
        fs::create_dir(&lease_path).unwrap();

        for index in 0..5 {
            publish_state_aged(&target, &format!("new-{index}"), index + 1);
        }

        assert!(
            retained.is_dir(),
            "invalid lock metadata must fail closed by retaining the generation"
        );
        assert!(generation_dirs(&target).len() > 3);
    }

    #[test]
    fn invalid_utf8_pointer_never_revives_stale_legacy_directory() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        fs::create_dir(&target).unwrap();
        fs::write(target.join("state"), "stale legacy").unwrap();
        fs::write(pointer_path_for(&target).unwrap(), [0xff, 0xfe]).unwrap();

        let error = resolve_published_dir(&target).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidData);
    }

    #[test]
    fn unreadable_pointer_never_revives_stale_legacy_directory() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        fs::create_dir(&target).unwrap();
        fs::write(target.join("state"), "stale legacy").unwrap();

        let error = resolve_published_dir_with(&target, |_| {
            Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "simulated unreadable pointer",
            ))
        })
        .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
    }

    #[test]
    fn windows_replace_retry_accepts_only_sharing_contention() {
        assert!(is_windows_replace_contention(
            &io::Error::from_raw_os_error(ERROR_SHARING_VIOLATION.cast_signed())
        ));
        assert!(is_windows_replace_contention(
            &io::Error::from_raw_os_error(ERROR_LOCK_VIOLATION.cast_signed())
        ));
        assert!(!is_windows_replace_contention(
            &io::Error::from_raw_os_error(ERROR_ACCESS_DENIED.cast_signed())
        ));
        assert!(!is_windows_replace_contention(&io::Error::new(
            io::ErrorKind::InvalidData,
            "invalid pointer"
        )));
    }

    #[test]
    fn windows_replace_retry_stops_after_success() {
        let mut attempts = 0;
        let mut waits = Vec::new();

        retry_windows_replace_with(
            || {
                attempts += 1;
                if attempts < 3 {
                    Err(io::Error::from_raw_os_error(
                        ERROR_SHARING_VIOLATION.cast_signed(),
                    ))
                } else {
                    Ok(())
                }
            },
            |attempt| waits.push(attempt),
        )
        .unwrap();

        assert_eq!(attempts, 3);
        assert_eq!(waits, [0, 1]);
    }

    #[test]
    fn windows_replace_retry_is_bounded_and_returns_original_error() {
        let mut attempts = 0;
        let error = retry_windows_replace_with(
            || {
                attempts += 1;
                let code = if attempts == 1 {
                    ERROR_SHARING_VIOLATION
                } else {
                    ERROR_LOCK_VIOLATION
                };
                Err(io::Error::from_raw_os_error(code.cast_signed()))
            },
            |_| {},
        )
        .unwrap_err();

        assert_eq!(attempts, WINDOWS_REPLACE_MAX_ATTEMPTS);
        assert_eq!(
            error.raw_os_error(),
            Some(ERROR_SHARING_VIOLATION.cast_signed())
        );
    }

    #[test]
    fn windows_replace_retry_does_not_retry_access_denied() {
        let mut attempts = 0;
        let error = retry_windows_replace_with(
            || {
                attempts += 1;
                Err(io::Error::from_raw_os_error(
                    ERROR_ACCESS_DENIED.cast_signed(),
                ))
            },
            |_| panic!("non-contention errors must not wait"),
        )
        .unwrap_err();

        assert_eq!(attempts, 1);
        assert_eq!(
            error.raw_os_error(),
            Some(ERROR_ACCESS_DENIED.cast_signed())
        );
    }

    #[cfg(windows)]
    #[test]
    fn windows_pointer_reader_allows_delete_compatible_replacement() {
        use windows_sys::Win32::Storage::FileSystem::{
            FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE,
        };

        assert_eq!(
            windows_pointer_share_mode(),
            FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE
        );

        let dir = tempfile::tempdir().unwrap();
        let pointer = dir.path().join(".package.current");
        fs::write(&pointer, "old").unwrap();
        let held_reader = open_pointer_file(&pointer).unwrap();

        write_atomic(&pointer, b"new", 0o644).unwrap();

        assert_eq!(read_pointer(&pointer).unwrap(), "new");
        drop(held_reader);
    }

    #[test]
    fn generation_name_retries_a_retained_collision() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("package");
        let collision = target.with_file_name(format!(".package.generation-{:032x}", 7_u128));
        fs::create_dir(&collision).unwrap();
        let mut nonces = [7_u128, 8_u128].into_iter();

        let generation = generation_path_for_with(&target, || nonces.next().unwrap()).unwrap();

        assert_ne!(generation, collision);
        assert_eq!(
            generation.file_name().unwrap().to_string_lossy(),
            format!(".package.generation-{:032x}", 8_u128)
        );
    }

    #[test]
    fn write_atomic_removes_temp_file_when_it_cannot_replace_the_target() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("target");
        fs::create_dir_all(target.join("child")).unwrap();

        write_atomic(&target, b"secret", 0o600).unwrap_err();

        let entries: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|entry| entry.unwrap().file_name())
            .collect();
        assert_eq!(entries, [std::ffi::OsString::from("target")]);
    }

    /// Hew up to 0.15.0-rc5 wrote its secrets with the directory's permissions.
    #[cfg(windows)]
    #[test]
    fn a_secret_file_others_can_read_is_restricted_and_read_in_both_modes() {
        use std::io::Read as _;

        for strict_mode in [true, false] {
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("secret");
            fs::write(&path, "contents").unwrap();
            verify_owner_only_dacl(&File::open(&path).unwrap()).unwrap_err();

            let mut text = String::new();
            open_secret_file_windows(&path, strict_mode)
                .unwrap()
                .read_to_string(&mut text)
                .unwrap();

            assert_eq!(text, "contents");
            verify_owner_only_dacl(&File::open(&path).unwrap()).unwrap();
            assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 1);
        }
    }

    /// A program that keeps the file open, such as a backup or a scanner,
    /// stops the replacement but must not make the file read as empty.
    #[cfg(windows)]
    #[test]
    fn a_secret_file_that_cannot_be_replaced_is_still_whole() {
        use std::io::Read as _;

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("secret");
        fs::write(&path, "contents").unwrap();
        let _held = File::open(&path).unwrap();

        let error = open_secret_file_windows(&path, true).unwrap_err();
        assert!(
            error.to_string().contains("could not restrict it"),
            "{error}"
        );
        let mut text = String::new();
        open_secret_file_windows(&path, false)
            .unwrap()
            .read_to_string(&mut text)
            .unwrap();
        assert_eq!(text, "contents");
        assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 1);
    }

    #[cfg(unix)]
    #[test]
    fn write_atomic_removes_temp_file_on_file_size_limit() {
        const ENV_FLAG: &str = "HEW_TEST_WRITE_ATOMIC_FSIZE_CHILD";
        const TEST_NAME: &str =
            "atomic_fs::tests::write_atomic_removes_temp_file_on_file_size_limit";

        if std::env::var_os(ENV_FLAG).is_none() {
            let output = std::process::Command::new(std::env::current_exe().unwrap())
                .args(["--exact", TEST_NAME, "--nocapture"])
                .env(ENV_FLAG, "1")
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(
                output.status.success() && stdout.contains("1 passed"),
                "child failed with {:?}\nstdout:\n{stdout}\nstderr:\n{}",
                output.status.code(),
                String::from_utf8_lossy(&output.stderr),
            );
            return;
        }

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("target");
        fs::write(&path, "old-content").unwrap();

        let mut saved = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        // SAFETY: `saved` is a valid place for `getrlimit` to write to.
        let read = unsafe { libc::getrlimit(libc::RLIMIT_FSIZE, &raw mut saved) };
        assert_eq!(read, 0);
        // SAFETY: ignoring `SIGXFSZ` makes writes past `RLIMIT_FSIZE` return
        // `EFBIG` instead of terminating the child test process.
        let _ = unsafe { libc::signal(libc::SIGXFSZ, libc::SIG_IGN) };
        let reduced = libc::rlimit {
            rlim_cur: saved.rlim_cur.min(16),
            rlim_max: saved.rlim_max,
        };
        // SAFETY: `reduced` is a valid `rlimit` with `rlim_cur <= rlim_max`.
        if unsafe { libc::setrlimit(libc::RLIMIT_FSIZE, &raw const reduced) } != 0 {
            // Skip if this environment refuses `RLIMIT_FSIZE` changes.
            return;
        }
        let result = write_atomic(&path, &[b'x'; 4096], 0o644);
        // SAFETY: restoring the process's previous soft limit (`saved.rlim_cur <= saved.rlim_max`).
        let _ = unsafe { libc::setrlimit(libc::RLIMIT_FSIZE, &raw const saved) };

        let error = result.expect_err("write past RLIMIT_FSIZE must fail");
        assert_eq!(error.raw_os_error(), Some(libc::EFBIG), "{error}");
        assert_eq!(fs::read_to_string(&path).unwrap(), "old-content");
        let entries: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|entry| entry.unwrap().file_name())
            .collect();
        assert_eq!(entries, [std::ffi::OsString::from("target")]);
    }
}
