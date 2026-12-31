//! Finished programs, kept so that building an unchanged one again only
//! copies it.
//!
//! An entry is found by what a build is asked for: its arguments, the
//! environment, the compiler, the runtime and the linker. It is used while
//! every question the frontend asked the file system still has the answer that
//! build got: the contents of each file it read, the files it looked for
//! without finding them, and the sources in each folder it listed.
//!
//! The same [`Store`] keeps the parts of a large program's machine code, for a
//! build after an edit.

use std::ffi::{OsStr, OsString};
use std::fs::{File, OpenOptions};
use std::io::Write as _;
use std::path::{Path, PathBuf};

use crate::compile::CompileOptions;
use crate::link::{self, LinkOptions};
use crate::target::TargetSpec;
use hew_codegen_rs::store::Store;
use hew_compile::Observation;
use hew_types::timing::Phase;
use serde::{Deserialize, Serialize};

/// The cache's folder, or `off`.
pub(crate) const VARIABLE: &str = "HEW_CACHE";

/// Changes with the layout of an entry and with the parts of a key.
const FORMAT: &str = "hew program 2";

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

/// The folder of the kept build products, unless the cache is off or this user
/// has no folder for caches.
pub(crate) fn directory() -> Option<PathBuf> {
    let cache = match std::env::var_os(VARIABLE).filter(|value| !value.is_empty()) {
        Some(value) if value == "off" => return None,
        Some(value) => std::path::absolute(value).ok()?,
        None => user_cache()?.join("hew"),
    };
    Some(cache.join("builds"))
}

/// Where this build may keep what it makes.
pub(crate) fn store() -> Option<Store> {
    let covered = UNCACHED.iter().all(|name| std::env::var_os(name).is_none());
    directory().filter(|_| covered).map(Store::new)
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
    /// The runtime to link, when the caller found it.
    pub hew_lib: Option<&'a Path>,
}

/// What a build gives besides the program.
#[derive(Debug, Default, Serialize, Deserialize)]
pub(crate) struct Built {
    /// Every file the build read.
    pub prerequisites: Vec<PathBuf>,
    /// The values each test takes, in the order of the program's tests.
    pub properties: Vec<Vec<hew_codec::property::Shape>>,
}

/// The place in the cache of the program that `build` makes.
#[derive(Debug)]
pub(crate) struct Slot<'a> {
    build: Build<'a>,
    store: Store,
    key: String,
}

/// What an entry holds besides the program.
#[derive(Debug, Serialize, Deserialize)]
struct Record<B, T> {
    observations: Vec<Observation>,
    built: B,
    /// What the build printed: the program's warnings.
    printed: T,
}

impl<'a> Slot<'a> {
    /// `None` when the cache is off, or when more decides this program than a
    /// key covers.
    pub(crate) fn of(build: Build<'a>) -> Option<Self> {
        Some(Self {
            store: store()?,
            key: key(&build)?,
            build,
        })
    }

    /// Write the kept program to `program`, print what its build printed and
    /// return what else it gave.
    pub(crate) fn load(&self, program: &Path) -> Option<Built> {
        let _phase = Phase::start("program cache");
        let entry = self.store.load(&self.key)?;
        let record = serde_json::from_slice::<Record<Built, String>>(entry.notes()).ok()?;
        let documents = &self.build.options.documents;
        if !record
            .observations
            .iter()
            .all(|observation| documents.holds(observation))
        {
            return None;
        }
        write_program(program, entry.product()).ok()?;
        hew_compile::err!("{}", record.printed);
        Some(record.built)
    }

    /// Keep the program that this build made.
    pub(crate) fn keep(&self, observations: Vec<Observation>, built: &Built, printed: &str) {
        let _phase = Phase::start("program cache");
        // A tool that was replaced during the build may have made some of it.
        if key(&self.build).as_ref() != Some(&self.key) {
            return;
        }
        let record = serde_json::to_vec(&Record {
            observations,
            built,
            printed,
        });
        if let Ok((record, program)) = record
            .map_err(Into::into)
            .and_then(|record| std::fs::read(self.build.output).map(|program| (record, program)))
        {
            self.store.keep(&self.key, &record, &program);
        }
    }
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

fn key(build: &Build<'_>) -> Option<String> {
    let Build {
        input,
        output,
        target,
        opt_level,
        options,
        hew_lib,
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
        && !target.is_wasm();
    if !plain {
        return None;
    }
    let lints = hew_types::LintId::ALL
        .iter()
        .map(|lint| lint_levels.level(*lint))
        .collect::<Vec<_>>();

    let mut parts = Vec::new();
    let mut add = |part: &[u8]| parts.push(part.to_vec());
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
         {rpath:?} {relocatable} {node_support:?} {module_search_paths:?} {entry_selection:?} \
         {test_entry_selections:?} {:?}",
        hew_compile::source_path_policy(),
    );
    add(asked.as_bytes());
    add(crate::diagnostic::presentation().as_bytes());
    for (name, value) in environment() {
        add(name.as_encoded_bytes());
        add(value.as_encoded_bytes());
    }
    add(&identity(&std::env::current_exe().ok()?));
    let found = hew_lib.map(Path::to_path_buf);
    for file in link::toolchain_files(target).into_iter().chain(found) {
        add(&identity(&file));
    }
    Some(hew_codegen_rs::store::key(parts.iter().map(Vec::as_slice)))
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
