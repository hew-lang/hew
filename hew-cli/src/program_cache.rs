//! Finished programs, kept so that building an unchanged one again only
//! copies it.
//!
//! An entry is found by what a build is asked for: its arguments, the
//! environment, the compiler, the runtime and the linker. It is used while
//! every question the frontend asked the file system still has the answer that
//! build got: the contents of each file it read, the files it looked for
//! without finding them, and the sources in each folder it listed.
//!
//! An entry is one file that carries its own checksum and appears complete or
//! not at all, so builds can share the cache, and a damaged entry only means a
//! build. Nothing here fails a build: a cache that cannot be used is not used.

use std::ffi::{OsStr, OsString};
use std::fs::{File, OpenOptions};
use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use hew_compile::Observation;
use hew_types::timing::Phase;
use serde::{Deserialize, Serialize};
use sha2::{Digest as _, Sha256};

use crate::compile::CompileOptions;
use crate::link::{self, LinkOptions};
use crate::target::TargetSpec;

/// The cache's folder, or `off`.
pub(crate) const VARIABLE: &str = "HEW_CACHE";

/// The entries used least recently go when there are more bytes than this.
const LIMIT: u64 = 1 << 30;

/// Changes with the layout of an entry and with the parts of a key.
const FORMAT: &str = "hew program 1";

const CHECKSUM: usize = 32;

/// Variables other than Hew's own that a C driver, a linker or a system SDK
/// reads.
const TOOL_VARIABLES: &[&str] = &[
    "CCC_OVERRIDE_OPTIONS",
    "COMPILER_PATH",
    "DEVELOPER_DIR",
    "GCC_EXEC_PREFIX",
    "GNUTARGET",
    "INCLUDE",
    "LDEMULATION",
    "LD_LIBRARY_PATH",
    "LD_RUN_PATH",
    "LIB",
    "LIBPATH",
    "LIBRARY_PATH",
    "LINK",
    "MACOSX_DEPLOYMENT_TARGET",
    "SDKROOT",
    "SOURCE_DATE_EPOCH",
    "VCToolsInstallDir",
    "WindowsSdkDir",
    "WindowsSDKVersion",
    "ZERO_AR_DATE",
];

/// Hew's own variables that say nothing about the program.
const OTHER_VARIABLES: &[&str] = &[VARIABLE, "HEW_MEASURE_TIMINGS", crate::watch::RUN_MARKER];

/// With one of these set, a build reads or writes files that no key covers.
const UNCACHED: &[&str] = &[
    "HEW_COVERAGE",
    "HEW_MACHINE_MUTATIONS",
    "HEW_MACHINE_PROOF_DIR",
    "HEW_SANITIZE_ADDRESS",
    "HEW_SANITIZE_THREAD",
];

/// The folder of the finished programs, unless the cache is off or this user
/// has no folder for caches.
pub(crate) fn directory() -> Option<PathBuf> {
    let cache = match std::env::var_os(VARIABLE).filter(|value| !value.is_empty()) {
        Some(value) if value == "off" => return None,
        Some(value) => std::path::absolute(value).ok()?,
        None => user_cache()?.join("hew"),
    };
    Some(cache.join("programs"))
}

fn user_cache() -> Option<PathBuf> {
    let folder = |name| {
        std::env::var_os(name)
            .map(PathBuf::from)
            .filter(|path| path.is_absolute())
    };
    if cfg!(windows) {
        folder("LOCALAPPDATA")
    } else if cfg!(target_os = "macos") {
        folder("HOME").map(|home| home.join("Library/Caches"))
    } else {
        folder("XDG_CACHE_HOME").or_else(|| folder("HOME").map(|home| home.join(".cache")))
    }
}

/// What a build is asked for, besides the program's own files.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Build<'a> {
    pub input: &'a Path,
    pub output: &'a Path,
    pub target: &'a TargetSpec,
    pub opt_level: hew_codegen_rs::OptLevel,
    pub options: &'a CompileOptions,
}

/// The place in the cache of the program that `build` makes.
#[derive(Debug)]
pub(crate) struct Slot<'a> {
    build: Build<'a>,
    directory: PathBuf,
    key: String,
}

/// What an entry holds besides the program.
#[derive(Debug, Serialize, Deserialize)]
struct Record {
    observations: Vec<Observation>,
    prerequisites: Vec<PathBuf>,
    /// What the build printed: the program's warnings.
    printed: String,
}

impl<'a> Slot<'a> {
    /// `None` when the cache is off, or when more decides this program than a
    /// key covers.
    pub(crate) fn of(build: Build<'a>) -> Option<Self> {
        Some(Self {
            directory: directory()?,
            key: key(&build)?,
            build,
        })
    }

    fn path(&self) -> PathBuf {
        self.directory.join(&self.key)
    }

    /// Write the kept program to `program`, print what its build printed and
    /// return the files it was built from.
    pub(crate) fn load(&self, program: &Path) -> Option<Vec<PathBuf>> {
        let _phase = Phase::start("program cache");
        let path = self.path();
        let bytes = std::fs::read(&path).ok()?;
        let Some((record, contents)) = open(&bytes) else {
            let _ = std::fs::remove_file(&path);
            return None;
        };
        if !record.observations.iter().all(Observation::holds) {
            return None;
        }
        write_program(program, contents).ok()?;
        if let Ok(entry) = OpenOptions::new().write(true).open(&path) {
            let _ = entry.set_modified(SystemTime::now());
        }
        hew_compile::err!("{}", record.printed);
        Some(record.prerequisites)
    }

    /// Keep the program that this build made.
    pub(crate) fn keep(
        &self,
        observations: Vec<Observation>,
        prerequisites: &[PathBuf],
        printed: String,
    ) {
        let _phase = Phase::start("program cache");
        // A tool that was replaced during the build may have made some of it.
        if key(&self.build).as_ref() != Some(&self.key) {
            return;
        }
        let record = Record {
            observations,
            prerequisites: prerequisites.to_vec(),
            printed,
        };
        let _ = self.write(&record);
    }

    fn write(&self, record: &Record) -> std::io::Result<()> {
        let record = serde_json::to_vec(record)?;
        let program = std::fs::read(self.build.output)?;
        let length = (record.len() as u64).to_le_bytes();
        let mut hash = Sha256::new();
        for part in [&length[..], &record, &program] {
            hash.update(part);
        }
        create_private(&self.directory)?;
        let mut entry = tempfile::Builder::new()
            .prefix("new-")
            .tempfile_in(&self.directory)?;
        for part in [&hash.finalize()[..], &length, &record, &program] {
            entry.write_all(part)?;
        }
        entry.persist(self.path())?;
        // Reading the folder takes longer than writing an entry, and only a
        // new key makes the cache larger.
        if self.key.starts_with('0') {
            prune(&self.directory, LIMIT)?;
        }
        Ok(())
    }
}

fn open(entry: &[u8]) -> Option<(Record, &[u8])> {
    let (checksum, rest) = entry.split_at_checked(CHECKSUM)?;
    if Sha256::digest(rest)[..] != *checksum {
        return None;
    }
    let (length, rest) = rest.split_first_chunk::<8>()?;
    let (record, program) =
        rest.split_at_checked(usize::try_from(u64::from_le_bytes(*length)).ok()?)?;
    Some((serde_json::from_slice(record).ok()?, program))
}

fn write_program(path: &Path, contents: &[u8]) -> std::io::Result<()> {
    let mut options = OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt as _;
        options.mode(0o777);
    }
    options.open(path)?.write_all(contents)
}

/// Programs run from here, so nobody else may write to it.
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

fn key(build: &Build<'_>) -> Option<String> {
    let Build {
        input,
        output,
        target,
        opt_level,
        options,
    } = *build;
    // Every option is named, so a new one has to be placed here.
    let CompileOptions {
        documents,
        handler_order,
        opt_level: _,
        coverage_map,
        no_typecheck,
        werror,
        target: _,
        pkg_path,
        project_dir,
        import_dirs,
        module_search_paths,
        entry_selection,
        test_entry_selections,
        host_admission,
        repl_fragment,
        lint_levels,
        link,
        node_support,
    } = options;
    let LinkOptions {
        runtime,
        temporary,
        rpath,
        relocatable,
    } = link;
    let plain = !hew_compile::command::contained()
        && documents.is_empty()
        && handler_order.is_empty()
        && coverage_map.is_none()
        && module_search_paths.is_none()
        && entry_selection.is_none()
        && test_entry_selections.is_empty()
        && !target.is_wasm()
        && UNCACHED.iter().all(|name| std::env::var_os(name).is_none());
    if !plain {
        return None;
    }
    let lints = hew_types::LintId::ALL
        .iter()
        .map(|lint| lint_levels.level(*lint))
        .collect::<Vec<_>>();

    let mut hash = Sha256::new();
    let mut add = |part: &[u8]| {
        hash.update((part.len() as u64).to_le_bytes());
        hash.update(part);
    };
    add(FORMAT.as_bytes());
    add(env!("HEW_EMITTER_IDENTITY").as_bytes());
    for path in [std::env::current_dir().ok()?.as_path(), input] {
        add(path.as_os_str().as_encoded_bytes());
    }
    // The program and its debug names carry the output's name.
    add(output.file_name()?.as_encoded_bytes());
    let asked = format!(
        "{target:?} {opt_level:?} {no_typecheck} {werror} {pkg_path:?} {project_dir:?} \
         {import_dirs:?} {host_admission:?} {repl_fragment} {lints:?} {runtime:?} {temporary} \
         {rpath:?} {relocatable} {node_support:?} {:?}",
        hew_compile::source_path_policy(),
    );
    add(asked.as_bytes());
    add(crate::diagnostic::presentation().as_bytes());
    for (name, value) in environment() {
        add(name.as_encoded_bytes());
        add(value.as_encoded_bytes());
    }
    add(&identity(&std::env::current_exe().ok()?));
    for file in link::toolchain_files(target) {
        add(&identity(&file));
    }
    let key = hash.finalize();
    Some(
        key.iter()
            .fold(String::new(), |hex, byte| hex + &format!("{byte:02x}")),
    )
}

fn environment() -> Vec<(OsString, OsString)> {
    let mut variables = std::env::vars_os()
        .filter(|(name, _)| {
            let own = name
                .to_str()
                .is_some_and(|name| name.starts_with("HEW_") && !OTHER_VARIABLES.contains(&name));
            own || TOOL_VARIABLES
                .iter()
                .any(|tool| name.eq_ignore_ascii_case(OsStr::new(tool)))
        })
        .collect::<Vec<_>>();
    variables.sort_unstable();
    variables
}

/// Which file is at `path`: a compiler or a runtime is far larger than a
/// program, so its contents are not read. Replacing a file changes this.
fn identity(path: &Path) -> Vec<u8> {
    let mut identity = path.as_os_str().as_encoded_bytes().to_vec();
    let Ok(meta) = File::open(path).and_then(|file| file.metadata()) else {
        return identity;
    };
    identity.extend(meta.len().to_le_bytes());
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt as _;
        for part in [
            meta.mtime(),
            meta.mtime_nsec(),
            meta.ctime(),
            meta.ctime_nsec(),
        ] {
            identity.extend(part.to_le_bytes());
        }
        identity.extend(meta.ino().to_le_bytes());
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::MetadataExt as _;
        for part in [meta.creation_time(), meta.last_write_time()] {
            identity.extend(part.to_le_bytes());
        }
    }
    identity
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_programs_used_least_recently_go_first() {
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
