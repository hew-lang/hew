//! Tarball packing and unpacking for package publishing.
//!
//! Produces reproducible `.tar.zst` archives with sorted entries and zeroed
//! timestamps. Respects `include`/`exclude` globs from the manifest.

use std::collections::BTreeSet;
use std::fmt;
use std::fs::OpenOptions;
use std::io::{self, Read, Write};
use std::path::{Component, Path, PathBuf};

use crate::package_fs::{CACHE_ARCHIVE_FILE, CACHE_METADATA_FILE};

const MIB: usize = 1024 * 1024;

/// The most bytes an archive may have, compressed and extracted, as the
/// registry limits them too.
#[derive(Debug, Clone, Copy)]
pub struct Limits {
    pub packed: usize,
    pub unpacked: u64,
}

/// For a package's source.
pub const SOURCE_LIMITS: Limits = Limits {
    packed: 10 * MIB,
    unpacked: 64 * MIB as u64,
};

/// For a prebuilt native library, which holds every crate it was built from.
pub const NATIVE_LIMITS: Limits = Limits {
    packed: 32 * MIB,
    unpacked: 256 * MIB as u64,
};

/// A native library compresses to three quarters of the size at this level.
/// Unpacking takes no longer.
const NATIVE_COMPRESSION: i32 = 19;

/// How much larger than its file contents a tar stream may be. It also holds a
/// header for each file, and the limit on contents does not see long names and
/// other metadata.
const MAX_ARCHIVE_METADATA_BYTES: u64 = 64 * MIB as u64;

/// Maximum total length of the file and directory paths in a tarball. Every
/// parent directory counts, so a short archive cannot name a huge tree.
const MAX_ARCHIVE_PATH_BYTES: u64 = 32 * 1024 * 1024;

/// Errors from tarball operations.
#[derive(Debug)]
pub enum TarballError {
    /// An I/O error occurred.
    Io(io::Error),
    /// The tarball exceeds the maximum allowed size.
    TooLarge { size: u64, max: u64 },
    /// The tarball is missing `hew.toml`.
    MissingManifest,
    /// The tarball contains an invalid path.
    InvalidPath(PathBuf),
    /// The tarball contains an unsupported entry type.
    UnsupportedEntryType { path: PathBuf, kind: String },
}

impl fmt::Display for TarballError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "tarball I/O error: {e}"),
            Self::TooLarge { size, max } => {
                write!(
                    f,
                    "tarball too large: {size} bytes exceeds {max} byte limit"
                )
            }
            Self::MissingManifest => write!(f, "tarball must contain hew.toml"),
            Self::InvalidPath(path) => {
                write!(
                    f,
                    "a package cannot hold `{}`: {}",
                    path.display(),
                    invalid_path_reason(path)
                )
            }
            Self::UnsupportedEntryType { path, kind } => {
                write!(
                    f,
                    "tarball entry `{}` has unsupported type {kind}",
                    path.display()
                )
            }
        }
    }
}

impl std::error::Error for TarballError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(e) => Some(e),
            Self::TooLarge { .. }
            | Self::MissingManifest
            | Self::InvalidPath(_)
            | Self::UnsupportedEntryType { .. } => None,
        }
    }
}

impl From<io::Error> for TarballError {
    fn from(e: io::Error) -> Self {
        Self::Io(e)
    }
}

/// Result of packing a tarball.
#[derive(Debug)]
pub struct PackResult {
    pub files: Vec<PathBuf>,
    /// The compressed tarball bytes.
    pub data: Vec<u8>,
    /// SHA-256 checksum in `"sha256:{hex}"` format.
    pub checksum: String,
}

/// Pack a directory into a compressed tarball.
///
/// - `dir`: the package directory to archive
/// - `exclude`: glob patterns to exclude (from manifest `exclude` field)
/// - `include`: if set, only files matching these patterns are included
///
/// Returns the compressed bytes and checksum.
///
/// # Errors
///
/// Returns [`TarballError::MissingManifest`] if no `hew.toml` is found,
/// [`TarballError::TooLarge`] if the result exceeds [`SOURCE_LIMITS`],
/// or [`TarballError::Io`] on I/O failures.
pub fn pack(
    dir: &Path,
    exclude: &[String],
    include: &[String],
) -> Result<PackResult, TarballError> {
    pack_with_manifest(dir, exclude, include, |_| Ok(()))
}

/// Like [`pack`], after `edit_manifest` has changed the packed `hew.toml`.
pub(crate) fn pack_with_manifest(
    dir: &Path,
    exclude: &[String],
    include: &[String],
    edit_manifest: impl FnOnce(&mut Vec<u8>) -> Result<(), TarballError>,
) -> Result<PackResult, TarballError> {
    let mut files = crate::package_fs::collect_package_snapshot(dir)?;
    files.retain(|file| is_packed(&file.path, exclude, include));

    let Some(manifest) = files.iter_mut().find(|file| file.path == "hew.toml") else {
        return Err(TarballError::MissingManifest);
    };
    edit_manifest(&mut manifest.contents)?;

    crate::native_archive::prepare(dir, &mut files)?;

    pack_files(&files, zstd::DEFAULT_COMPRESSION_LEVEL, SOURCE_LIMITS)
}

/// Pack a prebuilt native library with its descriptor.
pub(crate) fn pack_native(
    files: &[crate::package_fs::PackageFile],
) -> Result<PackResult, TarballError> {
    pack_files(files, NATIVE_COMPRESSION, NATIVE_LIMITS)
}

/// Whether the `exclude` and `include` patterns pack the file at `path`.
pub(crate) fn is_packed(path: &str, exclude: &[String], include: &[String]) -> bool {
    (include.is_empty() || matches_any_glob(path, include)) && !matches_any_glob(path, exclude)
}

fn pack_files(
    files: &[crate::package_fs::PackageFile],
    level: i32,
    limits: Limits,
) -> Result<PackResult, TarballError> {
    let mut tar_data = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_data);
        let mut paths = ArchivePaths::default();
        for file in files {
            let (path, canonical_path) = normalize_archive_path(Path::new(&file.path))?;
            reject_reserved_package_path(&path)?;
            paths.register(&path, &canonical_path, false)?;
            let mut header = tar::Header::new_gnu();
            header.set_size(file.contents.len() as u64);
            header.set_mode(0o644);
            header.set_uid(0);
            header.set_gid(0);
            header.set_mtime(0);
            header.set_cksum();

            builder.append_data(&mut header, &file.path, file.contents.as_slice())?;
        }
        builder.finish()?;
    }

    let compressed = zstd::encode_all(tar_data.as_slice(), level)
        .map_err(|e| TarballError::Io(io::Error::other(e)))?;

    if compressed.len() > limits.packed {
        return Err(TarballError::TooLarge {
            size: compressed.len() as u64,
            max: limits.packed as u64,
        });
    }

    Ok(PackResult {
        files: files.iter().map(|file| PathBuf::from(&file.path)).collect(),
        checksum: crate::package_fs::sha256_prefixed(&compressed),
        data: compressed,
    })
}

/// A reader that fails, rather than ends, after `max` bytes.
pub(crate) struct Limited<R> {
    inner: R,
    max: u64,
    left: u64,
}

impl<R: Read> Read for Limited<R> {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        let read = self.inner.read(buffer)?;
        self.left = self.left.checked_sub(read as u64).ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                format!("archive expands to more than {} bytes", self.max),
            )
        })?;
        Ok(read)
    }
}

/// Open a compressed tarball from an untrusted source for reading.
///
/// The tar library keeps an entry's long name and extended header whole in
/// memory and reads past skipped entries, so the stream itself has a limit: the
/// `max_bytes` that its files may hold, and room for metadata.
pub(crate) fn open(
    data: &[u8],
    max_bytes: u64,
) -> io::Result<tar::Archive<Limited<impl Read + '_>>> {
    let decoder = zstd::Decoder::new(data)
        .map_err(|error| io::Error::new(io::ErrorKind::InvalidData, error))?;
    let max = max_bytes + MAX_ARCHIVE_METADATA_BYTES;
    Ok(tar::Archive::new(Limited {
        inner: decoder,
        max,
        left: max,
    }))
}

/// Unpack a compressed tarball into a target directory.
///
/// # Errors
///
/// Returns [`TarballError`] when the archive is malformed, unsafe, or exceeds
/// the cumulative extraction limit.
pub fn unpack(data: &[u8], target: &Path) -> Result<(), TarballError> {
    unpack_with_limit(data, target, SOURCE_LIMITS.unpacked)
}

/// Unpack a prebuilt native library, which may be larger than a source archive.
pub(crate) fn unpack_native(data: &[u8], target: &Path) -> Result<(), TarballError> {
    unpack_with_limit(data, target, NATIVE_LIMITS.unpacked)
}

fn unpack_with_limit(data: &[u8], target: &Path, max_bytes: u64) -> Result<(), TarballError> {
    struct CleanupOnError {
        path: PathBuf,
        active: bool,
    }

    impl Drop for CleanupOnError {
        fn drop(&mut self) {
            if self.active {
                let _ = std::fs::remove_dir_all(&self.path);
            }
        }
    }

    let target_existed = target.exists();
    std::fs::create_dir_all(target)?;
    let mut cleanup = CleanupOnError {
        path: target.to_path_buf(),
        active: !target_existed,
    };

    let mut archive = open(data, max_bytes)?;
    let mut total_bytes = 0_u64;
    let mut found_manifest = false;
    let mut paths = ArchivePaths::default();

    for entry in archive.entries()? {
        let mut entry = entry?;
        let original_path = entry.path()?.into_owned();
        let (normalized_path, canonical_path) = normalize_archive_path(&original_path)?;
        reject_reserved_package_path(&normalized_path)?;
        let target_path = target.join(&normalized_path);
        let entry_type = entry.header().entry_type();

        if entry_type.is_dir() {
            paths.register(&normalized_path, &canonical_path, true)?;
            std::fs::create_dir_all(&target_path)?;
            continue;
        }

        if !entry_type.is_file() {
            return Err(TarballError::UnsupportedEntryType {
                path: normalized_path,
                kind: format!("{entry_type:?}"),
            });
        }
        paths.register(&normalized_path, &canonical_path, false)?;
        if normalized_path == Path::new("hew.toml") {
            found_manifest = true;
        }

        if let Some(parent) = target_path.parent() {
            std::fs::create_dir_all(parent)?;
        }

        let mut output = OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&target_path)?;
        let mut buffer = [0_u8; 8192];
        loop {
            let bytes_read = entry.read(&mut buffer)?;
            if bytes_read == 0 {
                break;
            }
            total_bytes += bytes_read as u64;
            if total_bytes > max_bytes {
                return Err(TarballError::TooLarge {
                    size: total_bytes,
                    max: max_bytes,
                });
            }
            output.write_all(&buffer[..bytes_read])?;
        }
        output.sync_all()?;
    }

    if !found_manifest {
        return Err(TarballError::MissingManifest);
    }

    cleanup.active = false;
    Ok(())
}

/// The checksum of the files in an archive of either kind.
pub(crate) fn unpacked_tree_checksum(data: &[u8]) -> Result<String, TarballError> {
    use std::collections::BTreeMap;

    let mut archive = open(data, NATIVE_LIMITS.unpacked)?;
    let mut files = BTreeMap::<String, Vec<u8>>::new();
    let mut total_bytes = 0_u64;
    let mut found_manifest = false;
    let mut paths = ArchivePaths::default();

    for entry in archive.entries()? {
        let mut entry = entry?;
        let original_path = entry.path()?.into_owned();
        let (normalized_path, canonical_path) = normalize_archive_path(&original_path)?;
        reject_reserved_package_path(&normalized_path)?;
        let entry_type = entry.header().entry_type();
        if entry_type.is_dir() {
            paths.register(&normalized_path, &canonical_path, true)?;
            continue;
        }
        if !entry_type.is_file() {
            return Err(TarballError::UnsupportedEntryType {
                path: normalized_path,
                kind: format!("{entry_type:?}"),
            });
        }
        paths.register(&normalized_path, &canonical_path, false)?;
        if normalized_path == Path::new("hew.toml") {
            found_manifest = true;
        }
        let mut contents = Vec::new();
        let mut buffer = [0_u8; 8192];
        loop {
            let bytes_read = entry.read(&mut buffer)?;
            if bytes_read == 0 {
                break;
            }
            total_bytes = total_bytes.saturating_add(bytes_read as u64);
            if total_bytes > NATIVE_LIMITS.unpacked {
                return Err(TarballError::TooLarge {
                    size: total_bytes,
                    max: NATIVE_LIMITS.unpacked,
                });
            }
            contents.extend_from_slice(&buffer[..bytes_read]);
        }
        files.insert(canonical_path, contents);
    }

    if !found_manifest {
        return Err(TarballError::MissingManifest);
    }

    let mut digest = crate::package_fs::TreeDigest::new();
    for (path, contents) in files {
        digest.add_file(&path, &contents);
    }
    Ok(digest.finish())
}

fn reject_reserved_package_path(path: &Path) -> Result<(), TarballError> {
    let has_skipped_directory = path.components().any(|component| {
        component.as_os_str().to_str().is_some_and(|name| {
            crate::package_fs::is_skipped_package_dir(&name.to_ascii_lowercase())
        })
    });
    let is_cache_file = path.file_name().is_some_and(|name| {
        name.eq_ignore_ascii_case(CACHE_METADATA_FILE)
            || name.eq_ignore_ascii_case(CACHE_ARCHIVE_FILE)
    });
    if has_skipped_directory || is_cache_file {
        Err(TarballError::InvalidPath(path.to_path_buf()))
    } else {
        Ok(())
    }
}

/// Why [`TarballError::InvalidPath`] refuses `path`.
fn invalid_path_reason(path: &Path) -> &'static str {
    if path.is_absolute()
        || path
            .components()
            .any(|part| matches!(part, Component::ParentDir))
    {
        "its path leads out of the package"
    } else if normalize_archive_path(path).is_err() {
        "some systems cannot store that name. A name may not contain a backslash, a control \
         character or any of `:<>\"|?*`, end in a dot or a space, or be one that Windows \
         reserves, such as `aux`, `nul` or `com1` with any extension"
    } else if reject_reserved_package_path(path).is_err() {
        "Hew keeps that name for its own files"
    } else {
        "another entry has the same path, apart from upper and lower case, or is a file where \
         this one needs a directory"
    }
}

fn is_windows_reserved_name(component: &str) -> bool {
    let stem = component
        .split('.')
        .next()
        .unwrap_or(component)
        .trim_end_matches(' ');
    let stem = stem.to_ascii_uppercase();
    if matches!(
        stem.as_str(),
        "CON" | "PRN" | "AUX" | "NUL" | "CONIN$" | "CONOUT$"
    ) {
        return true;
    }
    // Windows reads the superscript digits as port numbers too.
    stem.strip_prefix("COM")
        .or_else(|| stem.strip_prefix("LPT"))
        .is_some_and(|port| {
            let mut port = port.chars();
            matches!(port.next(), Some('0'..='9' | '¹' | '²' | '³')) && port.next().is_none()
        })
}

fn normalize_archive_path(path: &Path) -> Result<(PathBuf, String), TarballError> {
    let raw = path
        .to_str()
        .ok_or_else(|| TarballError::InvalidPath(path.to_path_buf()))?;
    // Reject the characters that Windows cannot store before calling
    // `path.components()`: it splits `a\b` into two components and reads `a:b`
    // as a drive or as a second stream of the file `a`.
    if raw
        .bytes()
        .any(|b| br#"\:<>"|?*"#.contains(&b) || b.is_ascii_control())
    {
        return Err(TarballError::InvalidPath(path.to_path_buf()));
    }

    let mut canonical_components = Vec::new();
    for component in path.components() {
        match component {
            Component::Normal(part) => {
                let utf8 = part
                    .to_str()
                    .ok_or_else(|| TarballError::InvalidPath(path.to_path_buf()))?;
                if utf8.ends_with('.') || utf8.ends_with(' ') || is_windows_reserved_name(utf8) {
                    return Err(TarballError::InvalidPath(path.to_path_buf()));
                }
                canonical_components.push(utf8);
            }
            Component::CurDir => {}
            Component::ParentDir | Component::RootDir | Component::Prefix(_) => {
                return Err(TarballError::InvalidPath(path.to_path_buf()));
            }
        }
    }

    if canonical_components.is_empty() {
        return Err(TarballError::InvalidPath(path.to_path_buf()));
    }

    // Both keep the archive's `/` on Windows, where a path joined from its
    // parts would name an entry with a backslash in an error.
    let canonical = canonical_components.join("/");
    Ok((PathBuf::from(&canonical), canonical))
}

#[derive(Default)]
struct ArchivePaths {
    explicit: BTreeSet<String>,
    files: BTreeSet<String>,
    directories: BTreeSet<String>,
    /// Total length of the paths above.
    bytes: u64,
}

impl ArchivePaths {
    fn register(
        &mut self,
        path: &Path,
        canonical_path: &str,
        is_directory: bool,
    ) -> Result<(), TarballError> {
        let folded = canonical_path.to_lowercase();
        self.count(&folded)?;
        if !self.explicit.insert(folded.clone()) {
            return Err(TarballError::InvalidPath(path.to_path_buf()));
        }

        let mut ancestor = folded.as_str();
        while let Some((parent, _)) = ancestor.rsplit_once('/') {
            if self.files.contains(parent) {
                return Err(TarballError::InvalidPath(path.to_path_buf()));
            }
            // A known directory's own parents were checked when it was added.
            if self.directories.contains(parent) {
                break;
            }
            self.count(parent)?;
            self.directories.insert(parent.to_owned());
            ancestor = parent;
        }

        if is_directory {
            if self.files.contains(&folded) {
                return Err(TarballError::InvalidPath(path.to_path_buf()));
            }
            self.directories.insert(folded);
        } else {
            if self.directories.contains(&folded) {
                return Err(TarballError::InvalidPath(path.to_path_buf()));
            }
            self.files.insert(folded);
        }
        Ok(())
    }

    fn count(&mut self, path: &str) -> Result<(), TarballError> {
        self.bytes += path.len() as u64;
        if self.bytes > MAX_ARCHIVE_PATH_BYTES {
            return Err(TarballError::TooLarge {
                size: self.bytes,
                max: MAX_ARCHIVE_PATH_BYTES,
            });
        }
        Ok(())
    }
}

/// Compute the SHA-256 checksum of raw bytes.
///
/// Returns `"sha256:{hex}"` format.
#[must_use]
pub fn checksum_bytes(data: &[u8]) -> String {
    crate::package_fs::sha256_prefixed(data)
}

fn matches_any_glob(path: &str, patterns: &[String]) -> bool {
    patterns.iter().any(|pat| glob_match(pat, path))
}

/// Match a path against a simple glob pattern.
///
/// Supports:
/// - `*` — matches any characters within a single path segment
/// - `**` — matches any number of path segments
/// - Literal characters
#[expect(
    clippy::similar_names,
    reason = "pat_parts and path_parts are distinct concepts"
)]
fn glob_match(pattern: &str, path: &str) -> bool {
    let pat_parts: Vec<&str> = pattern.split('/').collect();
    let path_parts: Vec<&str> = path.split('/').collect();
    glob_match_parts(&pat_parts, &path_parts)
}

fn glob_match_parts(pattern: &[&str], path: &[&str]) -> bool {
    if pattern.is_empty() {
        return path.is_empty();
    }
    if pattern[0] == "**" {
        for i in 0..=path.len() {
            if glob_match_parts(&pattern[1..], &path[i..]) {
                return true;
            }
        }
        return false;
    }
    if path.is_empty() {
        return false;
    }
    if segment_match(pattern[0], path[0]) {
        glob_match_parts(&pattern[1..], &path[1..])
    } else {
        false
    }
}

fn segment_match(pattern: &str, segment: &str) -> bool {
    if pattern == "*" {
        return true;
    }
    if !pattern.contains('*') {
        return pattern == segment;
    }
    let parts: Vec<&str> = pattern.split('*').collect();
    if parts.len() == 2 {
        segment.starts_with(parts[0]) && segment.ends_with(parts[1])
    } else {
        pattern == segment
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn setup_package_dir() -> tempfile::TempDir {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("hew.toml"),
            "[package]\nname = \"test\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("main.hew"), "fn main() {}\n").unwrap();
        std::fs::create_dir(dir.path().join("src")).unwrap();
        std::fs::write(
            dir.path().join("src/lib.hew"),
            "fn add(a: i32, b: i32) -> i32 { a + b }\n",
        )
        .unwrap();
        dir
    }

    fn compressed_tar(entries: &[(&str, &[u8])]) -> Vec<u8> {
        let mut tar_data = Vec::new();
        {
            let mut builder = tar::Builder::new(&mut tar_data);
            for (path, contents) in entries {
                let mut header = tar::Header::new_gnu();
                header.set_size(contents.len() as u64);
                header.set_mode(0o644);
                header.set_uid(0);
                header.set_gid(0);
                header.set_mtime(0);
                header.set_cksum();
                builder.append_data(&mut header, *path, *contents).unwrap();
            }
            builder.finish().unwrap();
        }
        zstd::encode_all(tar_data.as_slice(), 22).unwrap()
    }

    fn compressed_raw_tar(entries: &[(&[u8], &[u8])]) -> Vec<u8> {
        let entries = entries
            .iter()
            .map(|(path, contents)| (*path, *contents, b'0'))
            .collect::<Vec<_>>();
        compressed_raw_tar_with_types(&entries)
    }

    fn compressed_raw_tar_with_types(entries: &[(&[u8], &[u8], u8)]) -> Vec<u8> {
        fn write_octal(field: &mut [u8], value: u64) {
            let width = field.len();
            let formatted = format!("{value:0width$o}\0", width = width - 1);
            field[..formatted.len()].copy_from_slice(formatted.as_bytes());
        }

        let mut tar_data = Vec::new();
        for (path, contents, entry_type) in entries {
            let mut header = [0_u8; 512];
            header[..path.len()].copy_from_slice(path);
            write_octal(&mut header[100..108], 0o644);
            write_octal(&mut header[108..116], 0);
            write_octal(&mut header[116..124], 0);
            write_octal(&mut header[124..136], contents.len() as u64);
            write_octal(&mut header[136..148], 0);
            header[148..156].fill(b' ');
            header[156] = *entry_type;
            header[257..263].copy_from_slice(b"ustar\0");
            header[263..265].copy_from_slice(b"00");
            let checksum: u32 = header.iter().map(|byte| u32::from(*byte)).sum();
            let checksum_str = format!("{checksum:06o}\0 ");
            header[148..156].copy_from_slice(checksum_str.as_bytes());
            tar_data.extend_from_slice(&header);
            tar_data.extend_from_slice(contents);
            let padding = (512 - (contents.len() % 512)) % 512;
            tar_data.extend(std::iter::repeat_n(0, padding));
        }
        tar_data.extend([0_u8; 1024]);
        zstd::encode_all(tar_data.as_slice(), 3).unwrap()
    }

    #[test]
    fn pack_and_unpack_roundtrip() {
        let src = setup_package_dir();
        let result = pack(src.path(), &[], &[]).unwrap();
        assert!(result.checksum.starts_with("sha256:"));
        assert!(!result.data.is_empty());

        let dst = tempfile::tempdir().unwrap();
        unpack(&result.data, dst.path()).unwrap();

        assert!(dst.path().join("hew.toml").exists());
        assert!(dst.path().join("main.hew").exists());
        assert!(dst.path().join("src/lib.hew").exists());

        let original = std::fs::read_to_string(src.path().join("main.hew")).unwrap();
        let unpacked = std::fs::read_to_string(dst.path().join("main.hew")).unwrap();
        assert_eq!(original, unpacked);
    }

    #[test]
    fn pack_is_deterministic() {
        let src = setup_package_dir();
        let r1 = pack(src.path(), &[], &[]).unwrap();
        let r2 = pack(src.path(), &[], &[]).unwrap();
        assert_eq!(r1.checksum, r2.checksum);
        assert_eq!(r1.data, r2.data);
    }

    #[test]
    fn packed_archive_tree_checksum_matches_directory_checksum() {
        let src = setup_package_dir();
        let packed = pack(src.path(), &[], &[]).unwrap();

        assert_eq!(
            unpacked_tree_checksum(&packed.data).unwrap(),
            crate::checksum::compute_dir_checksum(src.path()).unwrap()
        );
    }

    #[test]
    fn pack_excludes_patterns() {
        let src = setup_package_dir();
        std::fs::create_dir(src.path().join("tests")).unwrap();
        std::fs::write(src.path().join("tests/test.hew"), "test").unwrap();

        let result = pack(src.path(), &["tests/*".to_string()], &[]).unwrap();
        let dst = tempfile::tempdir().unwrap();
        unpack(&result.data, dst.path()).unwrap();

        assert!(dst.path().join("hew.toml").exists());
        assert!(!dst.path().join("tests/test.hew").exists());
    }

    #[test]
    fn pack_include_filter() {
        let src = setup_package_dir();
        std::fs::write(src.path().join("extra.txt"), "extra").unwrap();

        let result = pack(
            src.path(),
            &[],
            &["*.hew".to_string(), "hew.toml".to_string()],
        )
        .unwrap();
        let dst = tempfile::tempdir().unwrap();
        unpack(&result.data, dst.path()).unwrap();

        assert!(dst.path().join("hew.toml").exists());
        assert!(dst.path().join("main.hew").exists());
        assert!(!dst.path().join("extra.txt").exists());
    }

    #[test]
    fn pack_rejects_missing_manifest() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("main.hew"), "fn main() {}").unwrap();
        let result = pack(dir.path(), &[], &[]);
        assert!(matches!(result, Err(TarballError::MissingManifest)));
    }

    #[test]
    fn unpack_rejects_missing_manifest() {
        let tarball = compressed_tar(&[("main.hew", b"fn main() {}")]);
        let dst = tempfile::tempdir().unwrap();
        let result = unpack(&tarball, dst.path());
        assert!(matches!(result, Err(TarballError::MissingManifest)));
    }

    #[test]
    fn unpack_rejects_absolute_path() {
        let tarball =
            compressed_raw_tar(&[(b"/hew.toml", b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n")]);
        let dst = tempfile::tempdir().unwrap();
        let result = unpack(&tarball, dst.path());
        assert!(
            matches!(result, Err(TarballError::InvalidPath(path)) if path == Path::new("/hew.toml"))
        );
    }

    #[test]
    fn unpack_rejects_parent_dir_path() {
        let tarball = compressed_raw_tar(&[
            (b"hew.toml", b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n"),
            (b"../escape.txt", b"nope"),
        ]);
        let dst = tempfile::tempdir().unwrap();
        let result = unpack(&tarball, dst.path());
        assert!(
            matches!(result, Err(TarballError::InvalidPath(path)) if path == Path::new("../escape.txt"))
        );
    }

    #[test]
    fn archive_checksum_rejects_duplicate_normalized_paths() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let tarball =
            compressed_tar(&[("hew.toml", manifest), ("a", b"first"), ("./a", b"second")]);

        assert!(matches!(
            unpacked_tree_checksum(&tarball),
            Err(TarballError::InvalidPath(path)) if path == Path::new("a")
        ));
    }

    #[test]
    fn archive_checksum_rejects_file_directory_collision() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let tarball = compressed_raw_tar_with_types(&[
            (b"hew.toml", manifest, b'0'),
            (b"collision", b"", b'5'),
            (b"collision", b"file", b'0'),
        ]);

        assert!(matches!(
            unpacked_tree_checksum(&tarball),
            Err(TarballError::InvalidPath(path)) if path == Path::new("collision")
        ));
    }

    #[cfg(unix)]
    #[test]
    fn archive_checksum_rejects_non_utf8_path() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let tarball = compressed_raw_tar(&[(b"hew.toml", manifest), (b"bad-\xff", b"content")]);

        assert!(matches!(
            unpacked_tree_checksum(&tarball),
            Err(TarballError::InvalidPath(_))
        ));
    }

    #[test]
    fn unpack_rejects_cumulative_size_over_limit() {
        let large = vec![b'a'; 4096];
        let tarball = compressed_tar(&[
            ("hew.toml", b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n"),
            ("blob.bin", large.as_slice()),
        ]);
        let dst = tempfile::tempdir().unwrap();
        let result = unpack_with_limit(&tarball, dst.path(), 1024);
        assert!(matches!(
            result,
            Err(TarballError::TooLarge { max: 1024, .. })
        ));
    }

    #[test]
    fn pack_skips_git_and_target() {
        let src = setup_package_dir();
        std::fs::create_dir(src.path().join(".git")).unwrap();
        std::fs::write(src.path().join(".git/HEAD"), "ref").unwrap();
        std::fs::create_dir(src.path().join("target")).unwrap();
        std::fs::write(src.path().join("target/bin"), "binary").unwrap();

        let result = pack(src.path(), &[], &[]).unwrap();
        let dst = tempfile::tempdir().unwrap();
        unpack(&result.data, dst.path()).unwrap();

        assert!(!dst.path().join(".git").exists());
        assert!(!dst.path().join("target").exists());
    }

    #[cfg(unix)]
    #[test]
    fn pack_rejects_symlinks() {
        use std::os::unix::fs::symlink;

        let src = setup_package_dir();
        symlink(src.path().join("main.hew"), src.path().join("linked.hew")).unwrap();

        assert!(matches!(
            pack(src.path(), &[], &[]),
            Err(TarballError::Io(_))
        ));
    }

    #[test]
    fn checksum_bytes_format() {
        let data = b"hello world";
        let cksum = checksum_bytes(data);
        assert!(cksum.starts_with("sha256:"));
        assert_eq!(cksum.len(), 71);
    }

    #[test]
    fn checksum_bytes_is_deterministic() {
        let data = b"package tarball contents";
        assert_eq!(checksum_bytes(data), checksum_bytes(data));
    }

    #[test]
    fn checksum_bytes_detects_modification() {
        let original = b"original tarball";
        let modified = b"modified tarball";
        assert_ne!(checksum_bytes(original), checksum_bytes(modified));
    }

    #[test]
    fn pack_checksum_matches_tarball_bytes() {
        let src = setup_package_dir();
        let result = pack(src.path(), &[], &[]).unwrap();
        let recomputed = checksum_bytes(&result.data);
        assert_eq!(result.checksum, recomputed);
    }

    #[test]
    fn glob_match_star() {
        assert!(glob_match("*.hew", "main.hew"));
        assert!(!glob_match("*.hew", "main.rs"));
        assert!(glob_match("tests/*", "tests/test.hew"));
        assert!(!glob_match("tests/*", "src/main.hew"));
    }

    #[test]
    fn glob_match_doublestar() {
        assert!(glob_match("**/*.hew", "src/lib.hew"));
        assert!(glob_match("**/*.hew", "deep/nested/file.hew"));
        assert!(glob_match("src/**", "src/lib.hew"));
        assert!(glob_match("src/**", "src/deep/nested.hew"));
    }

    #[test]
    fn glob_match_literal() {
        assert!(glob_match("hew.toml", "hew.toml"));
        assert!(!glob_match("hew.toml", "other.toml"));
    }

    #[test]
    fn unpacked_tree_checksum_rejects_oversized_archive_without_full_read() {
        let mut tar_bytes = Vec::new();
        {
            let mut builder = tar::Builder::new(&mut tar_bytes);

            let manifest = b"[package]\nname = \"bomb\"\nversion = \"0.1.0\"\n";
            let mut header = tar::Header::new_gnu();
            header.set_size(manifest.len() as u64);
            header.set_mode(0o644);
            header.set_cksum();
            builder
                .append_data(&mut header, "hew.toml", &manifest[..])
                .unwrap();

            let oversized_len = NATIVE_LIMITS.unpacked + 1024;
            let mut bomb_header = tar::Header::new_gnu();
            bomb_header.set_size(oversized_len);
            bomb_header.set_mode(0o644);
            bomb_header.set_cksum();
            let zeros = std::io::repeat(0).take(oversized_len);
            builder
                .append_data(&mut bomb_header, "huge.bin", zeros)
                .unwrap();
            builder.finish().unwrap();
        }
        let compressed = zstd::encode_all(std::io::Cursor::new(tar_bytes), 3).unwrap();
        let err = unpacked_tree_checksum(&compressed).unwrap_err();
        assert!(
            matches!(err, TarballError::TooLarge { max, .. } if max == NATIVE_LIMITS.unpacked),
            "expected TooLarge, got {err:?}"
        );
    }

    /// The tar library keeps a long entry name whole in memory, so the limit
    /// on file contents alone does not stop it.
    #[test]
    fn an_endless_long_name_is_refused() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let name = vec![
            b'a';
            usize::try_from(NATIVE_LIMITS.unpacked + MAX_ARCHIVE_METADATA_BYTES)
                .unwrap()
        ];
        let tarball = compressed_raw_tar_with_types(&[
            (b"hew.toml", manifest, b'0'),
            (b"long", &name, b'L'),
            (b"file", b"", b'0'),
        ]);
        assert!(tarball.len() < 100_000);

        let target = tempfile::tempdir().unwrap();
        for error in [
            unpack(&tarball, &target.path().join("package")).unwrap_err(),
            unpacked_tree_checksum(&tarball).unwrap_err(),
        ] {
            assert!(
                error.to_string().contains("expands to more than"),
                "{error}"
            );
        }
    }

    #[test]
    fn a_path_with_too_many_directories_is_refused() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let path = "a/".repeat(50_000) + "b";
        let tarball = compressed_raw_tar_with_types(&[
            (b"hew.toml", manifest, b'0'),
            (b"long", path.as_bytes(), b'L'),
            (b"file", b"", b'0'),
        ]);
        let target = tempfile::tempdir().unwrap();
        for error in [
            unpack(&tarball, &target.path().join("package")).unwrap_err(),
            unpacked_tree_checksum(&tarball).unwrap_err(),
        ] {
            assert!(
                matches!(error, TarballError::TooLarge { max, .. } if max == MAX_ARCHIVE_PATH_BYTES),
                "{error}"
            );
        }
    }

    #[test]
    fn normalize_rejects_backslash_and_control_characters() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        for bad in [
            b"src\\lib.hew".as_slice(),
            b"bad\x01.hew".as_slice(),
            b"bad\n.hew".as_slice(),
            b"bad\x7f.hew".as_slice(),
            b"what?.hew".as_slice(),
            b"a<b.hew".as_slice(),
        ] {
            let tarball = compressed_raw_tar(&[(b"hew.toml", manifest), (bad, b"x")]);
            let dst = tempfile::tempdir().unwrap();
            assert!(
                matches!(
                    unpack(&tarball, dst.path()),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from unpack for {bad:?}"
            );
            assert!(
                matches!(
                    unpacked_tree_checksum(&tarball),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from checksum for {bad:?}"
            );
        }
    }

    #[test]
    fn normalize_rejects_windows_reserved_device_names() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        for bad in [
            "CON",
            "nul",
            "Aux.txt",
            "prn.hew",
            "COM1",
            "com9.log",
            "LPT1",
            "lpt9.hew",
            "src/con.hew",
            "CON .txt",
            "aux.tar.gz",
        ] {
            let tarball = compressed_tar(&[("hew.toml", manifest), (bad, b"x")]);
            let dst = tempfile::tempdir().unwrap();
            assert!(
                matches!(
                    unpack(&tarball, dst.path()),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from unpack for {bad:?}"
            );
            assert!(
                matches!(
                    unpacked_tree_checksum(&tarball),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from checksum for {bad:?}"
            );
        }

        // Names that merely share a prefix with a reserved device name stay valid.
        for allowed in [
            "console.hew",
            "control.hew",
            "com10.hew",
            "lpt.hew",
            "auxiliary.hew",
            "nullable.hew",
            "printf.hew",
        ] {
            let tarball = compressed_tar(&[("hew.toml", manifest), (allowed, b"ok")]);
            assert!(
                unpacked_tree_checksum(&tarball).is_ok(),
                "expected {allowed:?} to be accepted"
            );
        }
    }

    #[test]
    fn packing_refuses_what_unpacking_would() {
        let file = |path: &str| crate::package_fs::PackageFile {
            path: path.to_string(),
            contents: Vec::new(),
        };
        let pack = |files: &[_]| pack_files(files, zstd::DEFAULT_COMPRESSION_LEVEL, SOURCE_LIMITS);
        assert!(pack(&[file("hew.toml"), file("src/lib.hew")]).is_ok());
        for (refused, reason) in [
            ("aux.hew", "Windows"),
            ("Hew.toml", "upper and lower case"),
            ("Target/x.hew", "its own files"),
            ("../x.hew", "out of the package"),
        ] {
            let error = pack(&[file("hew.toml"), file(refused)]).unwrap_err();
            assert!(matches!(error, TarballError::InvalidPath(_)));
            let message = error.to_string();
            assert!(
                message.contains(refused) && message.contains(reason),
                "{message}"
            );
        }
    }

    #[test]
    fn normalize_rejects_trailing_dots_and_spaces() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        for bad in ["hew.toml.", "src /lib.hew", "foo.hew ", "trailing.."] {
            let tarball = compressed_tar(&[("hew.toml", manifest), (bad, b"x")]);
            let dst = tempfile::tempdir().unwrap();
            assert!(
                matches!(
                    unpack(&tarball, dst.path()),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from unpack for {bad:?}"
            );
            assert!(
                matches!(
                    unpacked_tree_checksum(&tarball),
                    Err(TarballError::InvalidPath(_))
                ),
                "expected InvalidPath from checksum for {bad:?}"
            );
        }
    }

    #[test]
    fn archive_rejects_case_folded_collisions() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let dup = compressed_tar(&[("hew.toml", manifest), ("HEW.TOML", manifest)]);
        let dst = tempfile::tempdir().unwrap();
        assert!(matches!(
            unpack(&dup, dst.path()),
            Err(TarballError::InvalidPath(path)) if path == Path::new("HEW.TOML")
        ));
        assert!(matches!(
            unpacked_tree_checksum(&dup),
            Err(TarballError::InvalidPath(path)) if path == Path::new("HEW.TOML")
        ));

        let nested = compressed_tar(&[
            ("hew.toml", manifest),
            ("src/lib.hew", b"a"),
            ("SRC/LIB.HEW", b"b"),
        ]);
        assert!(matches!(
            unpacked_tree_checksum(&nested),
            Err(TarballError::InvalidPath(path)) if path == Path::new("SRC/LIB.HEW")
        ));

        let file_dir = compressed_raw_tar_with_types(&[
            (b"hew.toml", manifest, b'0'),
            (b"dir", b"file", b'0'),
            (b"DIR/child.hew", b"child", b'0'),
        ]);
        assert!(matches!(
            unpacked_tree_checksum(&file_dir),
            Err(TarballError::InvalidPath(path)) if path == Path::new("DIR/child.hew")
        ));

        let dir_file = compressed_raw_tar_with_types(&[
            (b"hew.toml", manifest, b'0'),
            (b"DIR", b"", b'5'),
            (b"dir", b"file", b'0'),
        ]);
        assert!(matches!(
            unpacked_tree_checksum(&dir_file),
            Err(TarballError::InvalidPath(path)) if path == Path::new("dir")
        ));
    }

    #[test]
    fn unpack_refuses_to_overwrite_existing_file() {
        let manifest = b"[package]\nname=\"x\"\nversion=\"1.0.0\"\n";
        let tarball = compressed_tar(&[("hew.toml", manifest)]);
        let dst = tempfile::tempdir().unwrap();
        let existing = dst.path().join("hew.toml");
        std::fs::write(&existing, b"keep-me").unwrap();

        let err = unpack(&tarball, dst.path()).unwrap_err();
        assert!(matches!(err, TarballError::Io(e) if e.kind() == io::ErrorKind::AlreadyExists));
        assert_eq!(std::fs::read(&existing).unwrap(), b"keep-me");
    }
}
