//! Building a package's `[native]` code into link inputs.
//!
//! [`build`] is the one place a package's native code is built: the Rust crate
//! (through Cargo), the C, C++ and assembly sources (through the C driver Hew links
//! with) and the system libraries (`pkg-config`, `link-libs`, `lib-dirs`). It
//! returns everything the final link needs from that package, plus the files
//! the build read, so `hew build --emit-deps` can name them.
//!
//! The caller supplies the C toolchain ([`NativeToolchain`]) because the driver
//! and its target flags belong to the linker driver, not to the manifest.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::{Arc, Mutex, PoisonError};

use sha2::{Digest, Sha256};

use crate::manifest::{HewManifest, LinkLib, NativeInputs, NativeOs, RustCrate, SourceLanguage};

/// The symbol prefix the Hew runtime owns. Package C and C++ code may not
/// define symbols under it.
const RESERVED_PREFIX: &str = "hew_";

/// Serial for temporary object names. In-process test compiles build on
/// several threads, so the process id alone does not make a name unique.
static NEXT_TEMPORARY: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// How native sources compile for the current target.
#[derive(Debug, Clone)]
pub struct NativeToolchain {
    /// Canonical target triple selected by the compiler driver.
    pub target: String,
    /// Entry package lock used to verify registry native artifacts.
    pub lockfile: Option<PathBuf>,
    /// Selects the `[native.<os>]` table.
    pub os: NativeOs,
    /// The C driver (`clang`, a gcc-compatible `cc`, or `HEW_CC`). It picks
    /// the C/C++ language from the source extension; assembly uses explicit `-x`.
    pub driver: String,
    /// Flags every compile carries: target, profile, PIC, CRT and sanitizer.
    pub flags: Vec<String>,
    /// Object file suffix for the target (`.o` or `.obj`).
    pub object_suffix: &'static str,
}

/// What one package's `[native]` section contributes to the final link.
/// Keep this value alive through linking to retain its cache generations.
#[derive(Debug, Clone, Default)]
pub struct NativeBuild {
    /// Archives and objects, linked before any system library.
    pub inputs: Vec<PathBuf>,
    /// Library search paths and system libraries, linked after every input.
    pub link_args: Vec<String>,
    /// Whether a C++ source was compiled; the link then needs the C++ runtime.
    pub compiles_cxx: bool,
    /// Files the build read: native sources, their headers and Rust sources.
    pub dependencies: Vec<PathBuf>,
    /// Retains immutable native archive generations through the final link.
    prebuilts: Vec<std::sync::Arc<crate::native_prebuilt::PrebuiltArtifact>>,
    /// Retains the library built from a registry package through the final link.
    built: Option<std::sync::Arc<crate::atomic_fs::PinnedDir>>,
}

/// The lock of the package rooted at `root`, for building its native code.
fn building(root: &Path) -> Arc<Mutex<()>> {
    static BUILDING: Mutex<BTreeMap<PathBuf, Arc<Mutex<()>>>> = Mutex::new(BTreeMap::new());
    let root = root.canonicalize().unwrap_or_else(|_| root.to_path_buf());
    let mut building = BUILDING.lock().unwrap_or_else(PoisonError::into_inner);
    Arc::clone(building.entry(root).or_default())
}

/// Build the `[native]` section of the package rooted at `root`.
///
/// Returns `Ok(None)` when the manifest has no `[native]` section.
///
/// # Errors
///
/// Returns the diagnostic text when the Rust crate's toolchain does not match
/// the runtime's (`E_NATIVE_TOOLCHAIN`), a build step fails
/// (`E_NATIVE_COMPILE`, `E_NATIVE_PKG_CONFIG`), or the Rust crate or a C or
/// C++ source of a package outside the `hew.` namespace defines a symbol
/// under the runtime's reserved prefix (`E_RESERVED_NATIVE_SYMBOL`).
pub fn build(
    root: &Path,
    manifest: &HewManifest,
    toolchain: &NativeToolchain,
) -> Result<Option<NativeBuild>, String> {
    let Some(native) = &manifest.native else {
        return Ok(None);
    };
    // Members of a workspace that are built at once can share a package. One
    // builds it, and the others find the result.
    let building = building(root);
    let _building = building.lock().unwrap_or_else(PoisonError::into_inner);
    let package = manifest.package.name.as_str();
    let mut out = NativeBuild::default();
    if let Some(rust) = native.rust_crate() {
        let prebuilt = crate::native_prebuilt::for_package(
            root,
            manifest,
            &toolchain.target,
            toolchain.lockfile.as_deref(),
        )?;
        let (artifact, label) = if let Some(prebuilt) = prebuilt {
            let artifact = prebuilt.path().to_path_buf();
            let label = format!(
                "native prebuilt `{}`",
                artifact.file_name().unwrap_or_default().display()
            );
            out.prebuilts.push(std::sync::Arc::new(prebuilt));
            (artifact, label)
        } else {
            let registry = RegistryCrate::prepare(root, manifest)?;
            let source = registry.as_ref().map_or(root, |registry| &registry.source);
            let mut paths = hew_compile::source_path_policy();
            if paths.prefixes().next().is_some() {
                let display = paths.display(root);
                let display = if display == root {
                    PathBuf::from("packages")
                        .join(package)
                        .join(&manifest.package.version)
                } else {
                    display
                };
                paths.insert(source, &display);
            }
            let (artifact, lib) = build_rust_crate(
                source,
                &rust,
                &embedded_rustc_identity(),
                &toolchain.target,
                &paths,
                registry.as_ref(),
            )?;
            let read = cargo_dep_info(&artifact.with_extension("d"));
            out.dependencies.extend(match &registry {
                Some(registry) => registry.originals(root, read),
                None => read,
            });
            let artifact = match registry {
                // A program loads a shared library from where it was linked, so
                // only an archive may move to a folder that a later build drops.
                Some(registry) if is_library_file(&artifact, "staticlib") => {
                    let built = registry.publish(root, &artifact)?;
                    let artifact = built.path().join(artifact.file_name().unwrap_or_default());
                    out.built = Some(std::sync::Arc::new(built));
                    artifact
                }
                _ => artifact,
            };
            (artifact, format!("Rust crate `{lib}`"))
        };
        refuse_reserved_symbols(&artifact, &label, package)?;
        out.dependencies.push(artifact.clone());
        out.inputs.push(artifact);
    }
    let inputs = native.inputs_for(toolchain.os);
    let compile_flags = pkg_config(package, &inputs.pkg_config, "--cflags")?;
    let link_flags = pkg_config(package, &inputs.pkg_config, "--libs")?;
    if !inputs.sources.is_empty() {
        let sources = SourceSet {
            root,
            package,
            inputs: &inputs,
            pkg_cflags: &compile_flags,
        };
        sources.compile(toolchain, &mut out)?;
    }
    for dir in &inputs.lib_dirs {
        out.link_args
            .push(format!("-L{}", root.join(dir).display()));
    }
    out.link_args.extend(link_flags);
    for lib in &inputs.link_libs {
        out.link_args.push(match LinkLib::of(lib) {
            LinkLib::Name(name) => format!("-l{name}"),
            LinkLib::Path(path) => root.join(path).display().to_string(),
        });
    }
    Ok(Some(out))
}

// ── C, C++ and assembly sources ──────────────────────────────────────────────────────

struct SourceSet<'a> {
    root: &'a Path,
    package: &'a str,
    inputs: &'a NativeInputs,
    pkg_cflags: &'a [String],
}

impl SourceSet<'_> {
    fn compile(&self, toolchain: &NativeToolchain, out: &mut NativeBuild) -> Result<(), String> {
        let c_args = self.args(toolchain, SourceLanguage::C);
        let cxx_args = self.args(toolchain, SourceLanguage::Cxx);
        let asm_args = self.args(toolchain, SourceLanguage::Assembly);
        let asm_cpp_args = self.args(toolchain, SourceLanguage::AssemblyWithCpp);
        let object_dir = self.object_dir(&command_key(
            self.root,
            &toolchain.driver,
            &c_args,
            &cxx_args,
            &asm_args,
            &asm_cpp_args,
        ))?;
        for source in &self.inputs.sources {
            let language = SourceLanguage::of(source)
                .ok_or_else(|| format!("{source}: not a C, C++ or assembly source"))?;
            let language = match language {
                SourceLanguage::Assembly | SourceLanguage::AssemblyWithCpp => {
                    assembly_language(language, &self.inputs.asflags)
                        .map_err(|e| self.compile_error(source, &e))?
                }
                other => other,
            };
            let path = self.root.join(source);
            if !path.is_file() {
                return Err(format!(
                    "error[E_NATIVE_COMPILE]: package `{}` lists source `{source}` in [native], \
                     but {} does not exist",
                    self.package,
                    path.display()
                ));
            }
            let object = object_dir.join(format!("{source}{}", toolchain.object_suffix));
            let depfile = object_dir.join(format!("{source}.d"));
            let args = match language {
                SourceLanguage::C => &c_args,
                SourceLanguage::Cxx => &cxx_args,
                SourceLanguage::Assembly => &asm_args,
                SourceLanguage::AssemblyWithCpp => &asm_cpp_args,
            };
            // Integrated assemblers cannot report `.include` dependencies.
            // Rebuild assembly rather than reuse an object with hidden inputs.
            let assembly = matches!(
                language,
                SourceLanguage::Assembly | SourceLanguage::AssemblyWithCpp
            );
            if assembly || fresh_dependencies(&object, &depfile).is_none() {
                let debug_object_name = (toolchain.os == NativeOs::Windows
                    && language != SourceLanguage::Assembly
                    && hew_compile::source_path_policy()
                        .prefixes()
                        .next()
                        .is_some())
                .then(|| format!("{source}{}", toolchain.object_suffix));
                compile_one(
                    &toolchain.driver,
                    args,
                    &path,
                    &object,
                    &depfile,
                    language,
                    debug_object_name.as_deref(),
                )
                .map_err(|stderr| self.compile_error(source, &stderr))?;
            }
            refuse_reserved_symbols(&object, &format!("`{source}`"), self.package)?;
            out.dependencies.push(path);
            out.dependencies.extend(read_depfile(&depfile));
            out.compiles_cxx |= language == SourceLanguage::Cxx;
            out.inputs.push(object);
        }
        Ok(())
    }

    /// Objects live under a directory named for the package root and the full
    /// command line, so a changed flag, define, target or profile never reuses
    /// an object, and neither does a copy of the package tree.
    ///
    /// The directory is `target/native/<key>` in the package; a package whose
    /// directory is read-only or forbidden builds under the system temporary
    /// directory instead. Any other error is reported for the real path.
    fn object_dir(&self, key: &str) -> Result<PathBuf, String> {
        let local = self.root.join("target").join("native").join(key);
        match std::fs::create_dir_all(&local) {
            Ok(()) => Ok(local),
            Err(error)
                if matches!(
                    error.kind(),
                    std::io::ErrorKind::PermissionDenied | std::io::ErrorKind::ReadOnlyFilesystem
                ) =>
            {
                Ok(std::env::temp_dir().join("runtime/hew-native").join(key))
            }
            Err(error) => Err(format!(
                "error[E_NATIVE_COMPILE]: cannot create {}: {error}",
                local.display()
            )),
        }
    }

    fn args(&self, toolchain: &NativeToolchain, language: SourceLanguage) -> Vec<String> {
        let mut args = toolchain.flags.clone();
        let paths = hew_compile::source_path_policy();
        for (source, display) in paths.prefixes().rev() {
            args.push(format!(
                "-ffile-prefix-map={}={}",
                source.display(),
                display.display()
            ));
        }
        args.extend_from_slice(self.pkg_cflags);
        for dir in &self.inputs.include_dirs {
            args.push(format!("-I{}", self.root.join(dir).display()));
        }
        if language != SourceLanguage::Assembly {
            args.extend(self.inputs.defines.iter().map(|d| format!("-D{d}")));
        }
        if matches!(
            language,
            SourceLanguage::Assembly | SourceLanguage::AssemblyWithCpp
        ) {
            args.extend([
                "-x".to_string(),
                if language == SourceLanguage::Assembly {
                    "assembler"
                } else {
                    "assembler-with-cpp"
                }
                .to_string(),
            ]);
        }
        args.extend_from_slice(match language {
            SourceLanguage::C => &self.inputs.cflags,
            SourceLanguage::Cxx => &self.inputs.cxxflags,
            SourceLanguage::Assembly | SourceLanguage::AssemblyWithCpp => &self.inputs.asflags,
        });
        if toolchain.os == NativeOs::Windows && paths.prefixes().next().is_some() {
            // COFF timestamps, the raw compiler command and the compilation
            // directory can escape prefix mapping. Keep debug records without
            // embedding these build inputs.
            args.push("-mno-incremental-linker-compatible".to_string());
            if language != SourceLanguage::Assembly {
                args.push("-gno-codeview-command-line".to_string());
                args.push("-fdebug-compilation-dir=.".to_string());
            }
        }
        args
    }

    fn compile_error(&self, source: &str, stderr: &str) -> String {
        format!(
            "error[E_NATIVE_COMPILE]: cannot compile `{source}` for package `{}`\n{}",
            self.package,
            stderr.trim_end()
        )
    }
}

/// Honour the driver's last explicit language selection, including the GNU
/// joined spelling, before choosing preprocessing and dependency flags.
fn assembly_language(default: SourceLanguage, flags: &[String]) -> Result<SourceLanguage, String> {
    let mut language = default;
    let mut flags = flags.iter();
    while let Some(flag) = flags.next() {
        let Some(joined) = flag.strip_prefix("-x") else {
            continue;
        };
        let name = if joined.is_empty() {
            flags
                .next()
                .map(String::as_str)
                .ok_or("asflags -x requires an assembly language")?
        } else {
            joined
        };
        language = match name {
            "assembler" => SourceLanguage::Assembly,
            "assembler-with-cpp" => SourceLanguage::AssemblyWithCpp,
            _ => {
                return Err(format!(
                    "asflags -x expects assembler or assembler-with-cpp, got {name}"
                ))
            }
        };
    }
    Ok(language)
}

fn command_key(
    root: &Path,
    driver: &str,
    c_args: &[String],
    cxx_args: &[String],
    asm_args: &[String],
    asm_cpp_args: &[String],
) -> String {
    let mut hasher = Sha256::new();
    // Dependency files name sources by absolute path, so an object built in
    // one location must not be reused from another.
    hasher.update(root.as_os_str().as_encoded_bytes());
    hasher.update([0]);
    for part in std::iter::once(driver)
        .chain(c_args.iter().map(String::as_str))
        .chain(std::iter::once("\0cxx"))
        .chain(cxx_args.iter().map(String::as_str))
        .chain(std::iter::once("\0asm"))
        .chain(asm_args.iter().map(String::as_str))
        .chain(std::iter::once("\0asm-cpp"))
        .chain(asm_cpp_args.iter().map(String::as_str))
    {
        hasher.update(part.as_bytes());
        hasher.update([0]);
    }
    hasher.finalize()[..8]
        .iter()
        .fold(String::new(), |mut key, byte| {
            let _ = write!(key, "{byte:02x}");
            key
        })
}

/// Compile `source` to `object`, writing its header dependencies to
/// `depfile`. Both land through a temporary name so a concurrent build of the
/// same package never links a half-written object.
fn compile_one(
    driver: &str,
    args: &[String],
    source: &Path,
    object: &Path,
    depfile: &Path,
    language: SourceLanguage,
    debug_object_name: Option<&str>,
) -> Result<(), String> {
    let parent = object
        .parent()
        .ok_or_else(|| format!("object path has no parent: {}", object.display()))?;
    std::fs::create_dir_all(parent)
        .map_err(|e| format!("cannot create {}: {e}", parent.display()))?;
    let serial = NEXT_TEMPORARY.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let unique = format!(".{}-{serial}.tmp", std::process::id());
    let object_tmp = append(object, &unique);
    let depfile_tmp = append(depfile, &unique);
    let mut command = Command::new(driver);
    command
        .args(args)
        .arg("-c")
        .arg(source)
        .arg("-o")
        .arg(&object_tmp);
    if let Some(name) = debug_object_name {
        // S_OBJNAME describes the logical object, not its atomic temporary file.
        command
            .arg("-Xclang")
            .arg(format!("-object-file-name={name}"));
    }
    if language != SourceLanguage::Assembly {
        command.arg("-MMD").arg("-MF").arg(&depfile_tmp);
    }
    let output = command
        .output()
        .map_err(|e| format!("cannot run the C compiler `{driver}`: {e}"))?;
    let stderr =
        hew_compile::source_path_policy().display_text(&String::from_utf8_lossy(&output.stderr));
    if !output.status.success() {
        let _ = std::fs::remove_file(&object_tmp);
        let _ = std::fs::remove_file(&depfile_tmp);
        return Err(stderr);
    }
    // Warnings are build output the package asked for (`-Wall` and friends).
    if !stderr.trim().is_empty() {
        hew_compile::err!("{stderr}");
    }
    if language != SourceLanguage::Assembly {
        std::fs::rename(&depfile_tmp, depfile)
            .map_err(|e| format!("cannot write {}: {e}", depfile.display()))?;
    }
    std::fs::rename(&object_tmp, object)
        .map_err(|e| format!("cannot write {}: {e}", object.display()))
}

fn append(path: &Path, suffix: &str) -> PathBuf {
    let mut name = path.as_os_str().to_owned();
    name.push(suffix);
    PathBuf::from(name)
}

/// The object's dependencies when it is newer than every one of them; `None`
/// when it must be rebuilt.
fn fresh_dependencies(object: &Path, depfile: &Path) -> Option<Vec<PathBuf>> {
    let built = std::fs::metadata(object).ok()?.modified().ok()?;
    let deps = read_depfile(depfile);
    if deps.is_empty() {
        return None;
    }
    deps.iter()
        .all(|dep| {
            std::fs::metadata(dep)
                .and_then(|meta| meta.modified())
                .is_ok_and(|modified| modified <= built)
        })
        .then_some(deps)
}

fn read_depfile(path: &Path) -> Vec<PathBuf> {
    std::fs::read_to_string(path)
        .map(|text| parse_depfile(&text))
        .unwrap_or_default()
}

/// The prerequisites of a Make-format dependency file, as written by
/// `cc -MMD` and Cargo: `target: dep dep \` with `\ ` escaping a space and
/// `$$` a dollar sign.
fn parse_depfile(text: &str) -> Vec<PathBuf> {
    let joined = text.replace("\\\r\n", " ").replace("\\\n", " ");
    let mut deps = Vec::new();
    for line in joined.lines() {
        // The target ends at the first `:` followed by whitespace or the end
        // of the line, so a Windows drive (`C:\`) stays inside a path.
        let bytes = line.as_bytes();
        let Some(colon) = (0..bytes.len())
            .find(|&i| bytes[i] == b':' && bytes.get(i + 1).is_none_or(u8::is_ascii_whitespace))
        else {
            continue;
        };
        let mut token = String::new();
        let mut chars = line[colon + 1..].chars().peekable();
        while let Some(c) = chars.next() {
            match c {
                '\\' if chars
                    .peek()
                    .is_some_and(|next| *next == ' ' || *next == '#') =>
                {
                    token.push(chars.next().unwrap_or(' '));
                }
                '$' if chars.peek() == Some(&'$') => {
                    chars.next();
                    token.push('$');
                }
                c if c.is_whitespace() => {
                    if !token.is_empty() {
                        deps.push(PathBuf::from(std::mem::take(&mut token)));
                    }
                }
                c => token.push(c),
            }
        }
        if !token.is_empty() {
            deps.push(PathBuf::from(token));
        }
    }
    deps
}

/// Cargo writes `<artifact>.d` beside each library it builds; it lists the
/// crate's Rust sources. A missing file only means no Rust sources reach the
/// dependency file.
fn cargo_dep_info(path: &Path) -> Vec<PathBuf> {
    read_depfile(path)
}

// ── Reserved runtime symbols ───────────────────────────────────────────────

/// Refuse a `hew_` definition in `artifact`, an object file, a Rust static
/// library or a Rust dynamic library. `origin` names what was built, such as
/// `` `bridge.c` `` or ``Rust crate `p_native` ``.
fn refuse_reserved_symbols(artifact: &Path, origin: &str, package: &str) -> Result<(), String> {
    if in_runtime_namespace(package) {
        return Ok(());
    }
    let reserved = reserved_definitions(artifact)?;
    if reserved.is_empty() {
        return Ok(());
    }
    let prefix = symbol_prefix(package);
    let mut message = String::new();
    for symbol in &reserved {
        let renamed = format!("{prefix}{}", &symbol[RESERVED_PREFIX.len()..]);
        let _ = write!(
            message,
            "error[E_RESERVED_NATIVE_SYMBOL]: {origin} in package `{package}` defines \
             `{symbol}`, but the `{RESERVED_PREFIX}` symbol prefix is reserved for the Hew \
             runtime\n  help: rename it to `{renamed}` here and in the `extern \"C\"` block \
             that declares it\n"
        );
    }
    Err(message.trim_end().to_string())
}

/// Whether `package` belongs to the `hew.` ecosystem namespace, whose
/// packages are the runtime's own and may define `hew_` symbols. The older
/// `hew::` spelling of a package name counts too.
fn in_runtime_namespace(package: &str) -> bool {
    package == "hew" || package.starts_with("hew.") || package.starts_with("hew::")
}

/// Global symbols `artifact` defines under the reserved prefix: functions,
/// data, thread-local variables and common symbols, in an object, or in every
/// member of an archive.
fn reserved_definitions(artifact: &Path) -> Result<Vec<String>, String> {
    use object::read::archive::ArchiveFile;
    use object::FileKind;

    let shown = artifact.display();
    let data = std::fs::read(artifact).map_err(|e| format!("cannot read {shown}: {e}"))?;
    let mut reserved = BTreeSet::new();
    if matches!(FileKind::parse(&*data), Ok(FileKind::Archive)) {
        let archive =
            ArchiveFile::parse(&*data).map_err(|e| format!("cannot read archive {shown}: {e}"))?;
        for member in archive.members() {
            let member = member.map_err(|e| format!("cannot read archive {shown}: {e}"))?;
            let bytes = member
                .data(&*data)
                .map_err(|e| format!("cannot read archive {shown}: {e}"))?;
            // Members that are not object files (bitcode, metadata) define
            // no linkable symbols.
            if let Ok(file) = object::File::parse(bytes) {
                collect_reserved(&file, &mut reserved);
            }
        }
    } else {
        let file =
            object::File::parse(&*data).map_err(|e| format!("cannot read object {shown}: {e}"))?;
        collect_reserved(&file, &mut reserved);
    }
    Ok(reserved.into_iter().collect())
}

fn collect_reserved(file: &object::File<'_>, reserved: &mut BTreeSet<String>) {
    use object::{Object as _, ObjectSymbol as _, SymbolKind};

    // Mach-O spells every C symbol with a leading underscore.
    let mangling = match file.format() {
        object::BinaryFormat::MachO => "_",
        _ => "",
    };
    let mut note = |name: &[u8]| {
        let reserved_name = std::str::from_utf8(name)
            .ok()
            .and_then(|name| name.strip_prefix(mangling))
            .filter(|name| name.starts_with(RESERVED_PREFIX));
        if let Some(name) = reserved_name {
            reserved.insert(name.to_string());
        }
    };
    // `is_definition` leaves out thread-local and common symbols, so a
    // definition is any global symbol that is not undefined.
    for symbol in file.symbols().chain(file.dynamic_symbols()) {
        if symbol.is_undefined()
            || !symbol.is_global()
            || matches!(symbol.kind(), SymbolKind::File | SymbolKind::Section)
        {
            continue;
        }
        note(symbol.name_bytes().unwrap_or_default());
    }
    // A PE library lists its symbols only in the export table.
    if let Ok(exports) = file.exports() {
        for export in exports.flatten() {
            if let object::NameOrOrdinal::Name(name) = export.name() {
                note(name);
            }
        }
    }
}

/// The symbol prefix to suggest for `package`: its name with every
/// non-identifier character as `_`, so `meshcore.roles` suggests
/// `meshcore_roles_`.
fn symbol_prefix(package: &str) -> String {
    let spelled: String = package
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() {
                c.to_ascii_lowercase()
            } else {
                '_'
            }
        })
        .collect();
    let prefix = spelled
        .split('_')
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>();
    if prefix.is_empty() {
        return "pkg_".to_string();
    }
    format!("{}_", prefix.join("_"))
}

// ── pkg-config ─────────────────────────────────────────────────────────────

/// Run `pkg-config <flag> <names>` (or `$PKG_CONFIG`) and split its output.
fn pkg_config(package: &str, names: &[String], flag: &str) -> Result<Vec<String>, String> {
    if names.is_empty() {
        return Ok(Vec::new());
    }
    let program = std::env::var("PKG_CONFIG").unwrap_or_else(|_| "pkg-config".to_string());
    let listed = names.join(", ");
    let output = Command::new(&program)
        .arg(flag)
        .args(names)
        .output()
        .map_err(|error| {
            format!(
                "error[E_NATIVE_PKG_CONFIG]: package `{package}` finds {listed} with pkg-config, \
                 but `{program}` cannot run: {error}\n  help: install pkg-config (or pkgconf), \
                 or name the libraries with `link-libs` and `lib-dirs` in a \
                 [native.<os>] table"
            )
        })?;
    if !output.status.success() {
        return Err(format!(
            "error[E_NATIVE_PKG_CONFIG]: package `{package}` needs {listed}, which pkg-config \
             cannot find\n{}",
            String::from_utf8_lossy(&output.stderr).trim_end()
        ));
    }
    Ok(split_flags(&String::from_utf8_lossy(&output.stdout)))
}

/// Split pkg-config output into arguments: whitespace separates them and `\`
/// escapes the next character.
fn split_flags(text: &str) -> Vec<String> {
    let mut flags = Vec::new();
    let mut flag = String::new();
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        match c {
            '\\' => flag.extend(chars.next()),
            c if c.is_whitespace() => {
                if !flag.is_empty() {
                    flags.push(std::mem::take(&mut flag));
                }
            }
            c => flag.push(c),
        }
    }
    if !flag.is_empty() {
        flags.push(flag);
    }
    flags
}

// ── Rust crates ────────────────────────────────────────────────────────────

/// The release and host identity of a rustc toolchain.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RustcIdentity {
    pub release: String,
    pub host: String,
}

impl std::fmt::Display for RustcIdentity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "rustc {} ({})", self.release, self.host)
    }
}

impl RustcIdentity {
    /// Parse the `<release> <host>` stamp `tools/hew-pkg/build.rs` embeds via
    /// `cargo:rustc-env=HEW_RUNTIME_RUSTC`.
    fn parse_stamp(text: &str) -> Option<Self> {
        let (release, host) = text.trim().split_once(' ')?;
        Some(Self {
            release: release.to_string(),
            host: host.to_string(),
        })
    }

    /// Parse the `release:`/`host:` lines out of full `rustc -vV` output.
    fn parse_verbose(text: &str) -> Option<Self> {
        let field = |name: &str| -> Option<String> {
            let prefix = format!("{name}: ");
            text.lines()
                .find_map(|line| line.strip_prefix(prefix.as_str()))
                .map(str::trim)
                .map(str::to_string)
        };
        Some(Self {
            release: field("release")?,
            host: field("host")?,
        })
    }
}

/// The rustc identity embedded while building the Hew runtime.
///
/// # Panics
///
/// Panics if the build stamp is malformed.
#[must_use]
pub fn embedded_rustc_identity() -> RustcIdentity {
    RustcIdentity::parse_stamp(env!("HEW_RUNTIME_RUSTC")).unwrap_or_else(|| {
        panic!(
            "HEW_RUNTIME_RUSTC={:?} embedded by tools/hew-pkg/build.rs is malformed",
            env!("HEW_RUNTIME_RUSTC")
        )
    })
}

/// The Rust crate of a package installed from a registry. Every build unpacks
/// the verified archive again, but into the folder that earlier builds of the
/// same archive used, so Cargo reuses what it compiled there.
pub(crate) struct RegistryCrate {
    /// `name@version`, for diagnostics: `source` is not the user's to edit.
    package: String,
    source: PathBuf,
    target_dir: PathBuf,
    /// Keeps other builds out of both folders until the library is copied out.
    _lock: crate::atomic_fs::FileLock,
}

impl RegistryCrate {
    /// Unpack the retained archive of the package installed at `root`, or
    /// return `None` for a package that did not come from a registry.
    fn prepare(root: &Path, manifest: &HewManifest) -> Result<Option<Self>, String> {
        let Some(provenance) = crate::registry::source_provenance(root, manifest)? else {
            return Ok(None);
        };
        // The Windows path limit leaves no room for a whole checksum.
        let checksum = provenance.archive_checksum.trim_start_matches("sha256:");
        let folder = root.join("target/native-build").join(format!(
            "{}-{}",
            embedded_rustc_identity().release,
            checksum.get(..16).unwrap_or(checksum)
        ));
        let registry = || -> std::io::Result<Self> {
            let lock = crate::atomic_fs::lock_exclusive(&folder)?;
            let source = folder.join("source");
            match std::fs::remove_dir_all(&source) {
                Err(error) if error.kind() != std::io::ErrorKind::NotFound => return Err(error),
                _ => {}
            }
            crate::tarball::unpack(&provenance.archive, &source).map_err(std::io::Error::other)?;
            backdate(&source)?;
            Ok(Self {
                package: format!("{}@{}", manifest.package.name, manifest.package.version),
                source,
                target_dir: folder.join("target"),
                _lock: lock,
            })
        };
        registry().map(Some).map_err(|error| {
            format!(
                "cannot prepare the Rust crate of `{}`: {error}",
                manifest.package.name
            )
        })
    }

    /// `paths` with the unpacked sources replaced by the installed files they
    /// are copies of.
    fn originals(&self, root: &Path, paths: Vec<PathBuf>) -> Vec<PathBuf> {
        paths
            .into_iter()
            .filter_map(|path| match path.strip_prefix(&self.source) {
                Ok(relative) => {
                    let original = root.join(relative);
                    original.is_file().then_some(original)
                }
                Err(_) => Some(path),
            })
            .collect()
    }

    /// Copy the built library to a folder of its own, which stays unchanged
    /// while it is linked, and let the next build in.
    fn publish(self, root: &Path, artifact: &Path) -> Result<crate::atomic_fs::PinnedDir, String> {
        let slot = root.join("target/native-library");
        let publish = || {
            let staged = crate::atomic_fs::StagedDir::new(&slot)?;
            std::fs::copy(
                artifact,
                staged.path().join(artifact.file_name().unwrap_or_default()),
            )?;
            staged.publish_pinned(&slot)
        };
        publish().map_err(|error| {
            format!(
                "cannot keep the native library of `{}`: {error}",
                self.package
            )
        })
    }
}

/// Give unpacked files one old modification time. Cargo compiles a crate again
/// when a source is newer than its last build, and unpacking makes every file
/// new although the archive is the same.
fn backdate(dir: &Path) -> std::io::Result<()> {
    // Cargo treats a time of zero as unknown.
    let time = std::time::UNIX_EPOCH + std::time::Duration::from_hours(24);
    for entry in std::fs::read_dir(dir)? {
        let entry = entry?;
        if entry.file_type()?.is_dir() {
            backdate(&entry.path())?;
        } else {
            std::fs::File::options()
                .write(true)
                .open(entry.path())?
                .set_modified(time)?;
        }
    }
    Ok(())
}

/// Query the rustc selected for a native crate directory.
fn crate_rustc_identity(
    crate_dir: &Path,
    rustc: &std::ffi::OsStr,
) -> Result<RustcIdentity, String> {
    let text = rustc_output(crate_dir, rustc, &["-vV"])?;
    RustcIdentity::parse_verbose(&text)
        .ok_or_else(|| format!("could not parse `rustc -vV` output:\n{text}"))
}

/// Run a `rustc` or `cargo` query, one at a time across processes. When the
/// crate's toolchain is missing, rustup's proxies install it first, and two
/// installs at once corrupt each other. `hew test` builds packages in parallel.
fn rustup_output(command: &mut Command) -> io::Result<Output> {
    rustup_output_locked(command, &crate::paths::hew_home().join("rustup"))
}

fn rustup_output_locked(command: &mut Command, lock: &Path) -> io::Result<Output> {
    // A home that can't hold the lock file doesn't stop the build.
    let _lock = crate::atomic_fs::lock_exclusive(lock).ok();
    command.output()
}

/// What the rustc selected for a native crate directory prints for `args`.
fn rustc_output(
    crate_dir: &Path,
    rustc: &std::ffi::OsStr,
    args: &[&str],
) -> Result<String, String> {
    let command = format!("rustc {}", args.join(" "));
    let output = rustup_output(Command::new(rustc).args(args).current_dir(crate_dir))
        .map_err(|e| format!("failed to run `{command}`: {e}"))?;
    if !output.status.success() {
        return Err(format!(
            "`{command}` failed: {}",
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    String::from_utf8(output.stdout)
        .map_err(|e| format!("`{command}` produced non-UTF-8 output: {e}"))
}

/// Library crate types a `[native]` Rust crate may build, in the order the
/// build prefers them. Cargo.toml's `[lib] crate-type` decides which it has.
const LINKABLE_CRATE_TYPES: [&str; 2] = ["staticlib", "cdylib"];

/// Check that the `[native]` Rust crate of the package at `root`, if it
/// declares one, builds a linkable library: its library target's crate types
/// include `staticlib` or `cdylib`. Reads `cargo metadata` without building,
/// so `hew check` and `hew pkg publish` refuse an unlinkable crate up front.
///
/// # Errors
///
/// Returns an `E_INVALID_NATIVE` diagnostic when the crate has no
/// `Cargo.toml`, `cargo metadata` fails, or no target builds a linkable type.
pub fn check_crate_shape(root: &Path, manifest: &HewManifest) -> Result<(), String> {
    let Some(rust) = manifest
        .native
        .as_ref()
        .and_then(crate::manifest::NativeLib::rust_crate)
    else {
        return Ok(());
    };
    let cargo_toml = crate_manifest(root, &rust)?;
    let metadata = cargo_metadata(&cargo_toml)?;
    let package = metadata["packages"]
        .as_array()
        .into_iter()
        .flatten()
        .find(|package| {
            package["manifest_path"]
                .as_str()
                .is_some_and(|path| same_file(Path::new(path), &cargo_toml))
        })
        .ok_or_else(|| {
            format!(
                "E_INVALID_NATIVE: cargo metadata does not describe {}",
                cargo_toml.display()
            )
        })?;
    let linkable = package["targets"]
        .as_array()
        .into_iter()
        .flatten()
        .any(|target| linkable_crate_type(target).is_some());
    if linkable {
        Ok(())
    } else {
        Err(format!(
            "E_INVALID_NATIVE: [native] crate {} builds no linkable library; add \
             `crate-type = [\"staticlib\"]` (or `\"cdylib\"`) to its [lib] table",
            cargo_toml.display()
        ))
    }
}

/// `cargo metadata` for the workspace of `cargo_toml`, without resolving its
/// dependencies.
fn cargo_metadata(cargo_toml: &Path) -> Result<serde_json::Value, String> {
    let mut command = Command::new("cargo");
    command
        .args([
            "metadata",
            "--no-deps",
            "--offline",
            "--format-version",
            "1",
            "--manifest-path",
        ])
        .arg(cargo_toml)
        .current_dir(cargo_toml.parent().unwrap_or_else(|| Path::new(".")));
    let out = rustup_output(&mut command)
        .map_err(|e| format!("E_INVALID_NATIVE: failed to run cargo metadata: {e}"))?;
    if !out.status.success() {
        return Err(format!(
            "E_INVALID_NATIVE: cargo metadata failed for [native] crate {}:\n{}",
            cargo_toml.display(),
            String::from_utf8_lossy(&out.stderr).trim_end()
        ));
    }
    serde_json::from_slice(&out.stdout)
        .map_err(|e| format!("E_INVALID_NATIVE: invalid cargo metadata: {e}"))
}

/// `paths` extended to every other directory Cargo and rustc name in the
/// objects of a native crate: a `CARGO_TARGET_DIR` outside the package or
/// spelled through an alias, an enclosing workspace, path dependencies beside
/// the package, registry sources, and the toolchain's own library sources.
///
/// Cargo's build directory reaches generated sources on every host and, on
/// Windows, each object with debug info: `CodeView` records its file name.
fn cargo_path_policy(
    crate_dir: &Path,
    cargo_toml: &Path,
    rustc: &std::ffi::OsStr,
    cargo_home: Option<&Path>,
    paths: &hew_compile::SourcePathPolicy,
) -> Result<hew_compile::SourcePathPolicy, String> {
    let mut policy = paths.clone();
    let metadata = cargo_metadata(cargo_toml)?;
    let directory = |metadata: &serde_json::Value, name: &str| {
        metadata[name].as_str().map(PathBuf::from).ok_or_else(|| {
            format!(
                "E_INVALID_NATIVE: cargo metadata for {} has no `{name}`",
                cargo_toml.display()
            )
        })
    };

    let mut visited = std::collections::BTreeSet::new();
    let mut pending = vec![(metadata.clone(), PathBuf::from("/workspace"))];
    while let Some((metadata, display)) = pending.pop() {
        let workspace = directory(&metadata, "workspace_root")?;
        // The package's own prefix already names a workspace inside it.
        if policy.display(&workspace) == workspace {
            policy.insert(&workspace, &display);
        }
        let packages = metadata["packages"].as_array().into_iter().flatten();
        visited.extend(
            packages
                .clone()
                .filter_map(|package| Path::new(package["manifest_path"].as_str()?).parent())
                .map(Path::to_path_buf),
        );
        let dependencies = packages
            .filter_map(|package| package["dependencies"].as_array())
            .flatten()
            .filter(|dependency| dependency["kind"] != "dev");
        for dependency in dependencies {
            if let (Some(name), Some(path)) =
                (dependency["name"].as_str(), dependency["path"].as_str())
            {
                if visited.insert(PathBuf::from(path)) {
                    let manifest = Path::new(path).join("Cargo.toml");
                    pending.push((
                        cargo_metadata(&manifest)?,
                        Path::new("/workspace").join(name),
                    ));
                }
            }
        }
    }

    if let Some(home) = cargo_home {
        policy.insert(home, Path::new("/cargo"));
    }
    // With the `rust-src` component installed, rustc names the library by its
    // host path; without it, by this virtual one.
    let sysroot = rustc_output(crate_dir, rustc, &["--print", "sysroot"])?;
    let version = rustc_output(crate_dir, rustc, &["-vV"])?;
    if let Some(commit) = version
        .lines()
        .find_map(|line| line.strip_prefix("commit-hash: "))
    {
        policy.insert(
            &Path::new(sysroot.trim_end()).join("lib/rustlib/src/rust"),
            &Path::new("/rustc").join(commit),
        );
    }
    for name in ["build_directory", "target_directory"] {
        policy.insert(&directory(&metadata, name)?, Path::new("/target"));
    }
    Ok(policy)
}

/// The preferred linkable crate type of a Cargo target description (from
/// `cargo metadata` or a `compiler-artifact` message), if it has one.
fn linkable_crate_type(target: &serde_json::Value) -> Option<&'static str> {
    let types: Vec<&str> = target["crate_types"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(serde_json::Value::as_str)
        .collect();
    LINKABLE_CRATE_TYPES
        .into_iter()
        .find(|linkable| types.contains(linkable))
}

/// The crate's `Cargo.toml`, which must exist.
fn crate_manifest(root: &Path, rust: &RustCrate<'_>) -> Result<PathBuf, String> {
    let crate_dir = root.join(rust.dir);
    let cargo_toml = crate_dir.join("Cargo.toml");
    if cargo_toml.is_file() {
        Ok(cargo_toml)
    } else {
        Err(format!(
            "E_INVALID_NATIVE: [native] crate at {} has no Cargo.toml",
            crate_dir.display()
        ))
    }
}

/// Whether two paths name the same file, comparing canonical forms when both
/// exist.
fn same_file(left: &Path, right: &Path) -> bool {
    match (left.canonicalize(), right.canonicalize()) {
        (Ok(left), Ok(right)) => left == right,
        _ => left == right,
    }
}

/// Whether `file` is the library Cargo produced for `crate_type`: the archive
/// for `staticlib`, the shared library for `cdylib`, never an import library.
pub(crate) fn is_library_file(file: &Path, crate_type: &str) -> bool {
    let extension = |path: &Path| {
        path.extension()
            .and_then(|extension| extension.to_str())
            .map(str::to_ascii_lowercase)
    };
    // `foo.dll.lib` and `foo.dll.a` link against `foo.dll`; they are not it.
    let import_library = file
        .file_stem()
        .and_then(|stem| extension(Path::new(stem)))
        .is_some_and(|stem_extension| stem_extension == "dll");
    match (crate_type, extension(file).as_deref()) {
        ("staticlib", Some("a" | "lib")) => !import_library,
        ("cdylib", Some("so" | "dylib" | "dll")) => true,
        _ => false,
    }
}

/// How a message names the crate: a registry package by its name, any other
/// crate by its directory.
fn crate_label(crate_dir: &Path, registry: Option<&RegistryCrate>) -> String {
    registry.map_or_else(
        || format!("[native] crate at {}", crate_dir.display()),
        |registry| format!("Rust crate of `{}`", registry.package),
    )
}

/// Refuse a rustc other than the one that built the Hew runtime, naming a fix
/// the user can apply.
fn require_rustc(
    crate_dir: &Path,
    rustc: &std::ffi::OsStr,
    expected: &RustcIdentity,
    registry: Option<&RegistryCrate>,
) -> Result<(), String> {
    let release = &expected.release;
    let crate_name = crate_label(crate_dir, registry);
    let actual = crate_rustc_identity(crate_dir, rustc).map_err(|error| {
        format!(
            "error[E_NATIVE_TOOLCHAIN]: no compatible native prebuilt is available, and building \
             the {crate_name} requires {expected}. Install Rust from https://rustup.rs, then run \
             `rustup toolchain install {release}`. {error}"
        )
    })?;
    if actual != *expected {
        let fix = if registry.is_some() {
            format!(
                "run `rustup toolchain install {release}`, then set the environment variable \
                 `RUSTUP_TOOLCHAIN={release}` for this command"
            )
        } else {
            format!(
                "pin {}/rust-toolchain.toml to release {release}",
                crate_dir.display()
            )
        };
        return Err(format!(
            "error[E_NATIVE_TOOLCHAIN]: the {crate_name} would build with {actual}, but the Hew \
             runtime (libhew.a) was built with {expected}. A mismatched rustc embeds an \
             incompatible libstd, and the final link would fail on a duplicate \
             `rust_eh_personality` symbol. Fix: {fix}."
        ));
    }
    Ok(())
}

/// What the terminal shows of Cargo's output. An author sees all of it for
/// their own crate. For a registry package, whose warnings are not the user's
/// to fix, one line says that it compiles, and the rest is held for a failure.
struct CrateProgress<'a> {
    registry_package: Option<&'a str>,
    announced: bool,
    held: String,
}

impl<'a> CrateProgress<'a> {
    fn new(registry_package: Option<&'a str>) -> Self {
        Self {
            registry_package,
            announced: false,
            held: String::new(),
        }
    }

    /// The text to print when Cargo writes `line`.
    fn show(&mut self, line: &str) -> String {
        let Some(package) = self.registry_package else {
            return line.to_string();
        };
        self.held.push_str(line);
        // Cargo names neither step when it reuses an earlier build.
        let works = line.contains("Compiling") || line.contains("Downloading");
        if self.announced || !works {
            return String::new();
        }
        self.announced = true;
        format!("Compiling the Rust crate of {package} (first use)\n")
    }
}

/// Run `command`, handing each line of its standard error to `show` as it
/// arrives, and return its status and standard output.
fn output_showing_progress(
    command: &mut Command,
    mut show: impl FnMut(&str),
) -> std::io::Result<std::process::Output> {
    use std::io::{BufRead as _, Read as _};
    let mut child = command
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()?;
    let mut stdout = child.stdout.take().expect("standard output is piped");
    let stderr = child.stderr.take().expect("standard error is piped");
    // Both pipes are read at once, so that neither can fill and stop Cargo.
    let read = std::thread::scope(|scope| {
        let messages = scope.spawn(move || {
            let mut messages = Vec::new();
            stdout.read_to_end(&mut messages).map(|_| messages)
        });
        let mut lines = std::io::BufReader::new(stderr);
        let mut line = Vec::new();
        let shown = loop {
            line.clear();
            match lines.read_until(b'\n', &mut line) {
                Ok(0) => break Ok(()),
                Ok(_) => show(&String::from_utf8_lossy(&line)),
                Err(error) => break Err(error),
            }
        };
        drop(lines);
        let messages = messages.join().expect("reading a pipe does not panic");
        shown.and(messages)
    });
    let status = child.wait()?;
    Ok(std::process::Output {
        status,
        stdout: read?,
        stderr: Vec::new(),
    })
}

/// Build a `[native]` Rust crate with Cargo's non-LTO `release-lib` profile
/// and return the produced library and its target name.
///
/// The artifact is the one Cargo reports: the `compiler-artifact` message for
/// the crate's own library target, its `staticlib` file if it builds one,
/// otherwise its `cdylib`. Cargo.toml is the one authority on the library's
/// name and type.
///
/// `expected` is the rustc identity `libhew.a` was built with: production
/// passes [`embedded_rustc_identity`]; tests pass a deliberately mismatching
/// value.
pub(crate) fn build_rust_crate(
    root: &Path,
    rust: &RustCrate<'_>,
    expected: &RustcIdentity,
    target: &str,
    paths: &hew_compile::SourcePathPolicy,
    registry: Option<&RegistryCrate>,
) -> Result<(PathBuf, String), String> {
    let cargo_toml = crate_manifest(root, rust)?;
    let crate_dir = root.join(rust.dir);

    // Refuse before cargo builds a static library with an incompatible libstd.
    let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| "rustc".into());
    require_rustc(&crate_dir, &rustc, expected, registry)?;

    // Run cargo from the crate directory (not just `--manifest-path`) so that
    // rustup resolves the package's `rust-toolchain.toml` by walking up from
    // the crate dir. The native staticlib must be built with the *same* rustc
    // as `libhew.a` so its embedded `libstd` is byte-identical and the linker
    // dedups `rust_eh_personality`; a mismatched toolchain re-introduces a
    // duplicate-symbol link failure. Define `release-lib` on the Cargo
    // command line so standalone packages inherit their own release settings
    // while always disabling LTO for a consumer-linkable archive. Stdout
    // carries Cargo's JSON messages; rendered diagnostics arrive on stderr.
    let mut command = Command::new("cargo");
    command
        .env("RUSTC", &rustc)
        .args([
            "rustc",
            "--lib",
            "--profile",
            "release-lib",
            "--config",
            r#"profile.release-lib.inherits="release""#,
            "--config",
            "profile.release-lib.lto=false",
            "--message-format=json-render-diagnostics",
            "--manifest-path",
        ])
        .arg(&cargo_toml)
        .args(["--target", target])
        .current_dir(&crate_dir)
        .stdin(std::process::Stdio::null());
    if let Some(registry) = registry {
        command.arg("--target-dir").arg(&registry.target_dir);
    }
    let mut paths = std::borrow::Cow::Borrowed(paths);
    if paths.prefixes().next().is_some() {
        let config = cargo_config2::Config::load_with_options(
            &crate_dir,
            cargo_config2::ResolveOptions::default().rustc(cargo_config2::PathAndArgs::new(&rustc)),
        )
        .map_err(|e| format!("failed to read native Cargo configuration: {e}"))?;
        let mut policy =
            cargo_path_policy(&crate_dir, &cargo_toml, &rustc, config.cargo_home(), &paths)?;
        if let Some(registry) = registry {
            policy.insert(&registry.target_dir, Path::new("/target"));
        }
        paths = std::borrow::Cow::Owned(policy);
        // Cargo's effective flags include environment, target and hierarchical
        // config precedence. Preserve them before adding dependency-wide remaps.
        let mut flags = config
            .rustflags(target)
            .map_err(|e| format!("failed to resolve native Cargo rustflags: {e}"))?
            .unwrap_or_default();
        for (source, display) in paths.prefixes().rev() {
            flags.push(format!(
                "--remap-path-prefix={}={}",
                source.display(),
                display.display()
            ));
        }
        command.env(
            "CARGO_ENCODED_RUSTFLAGS",
            flags
                .encode()
                .map_err(|e| format!("failed to encode native Cargo rustflags: {e}"))?,
        );
    }
    let mut progress = CrateProgress::new(registry.map(|registry| registry.package.as_str()));
    let output = output_showing_progress(&mut command, |line| {
        hew_compile::err!("{}", progress.show(&paths.display_text(line)));
    })
    .map_err(|e| format!("failed to run cargo: {e}"))?;
    if !output.status.success() {
        hew_compile::err!("{}", progress.held);
        return Err(format!(
            "cargo build failed for [native] crate {}",
            crate_dir.display()
        ));
    }
    if let Some(version) = other_hew_cabi(&output.stdout, env!("CARGO_PKG_VERSION")) {
        return Err(format!(
            "error[E_NATIVE_ABI]: the {} uses `hew-cabi` {version}, but this is Hew {}. Values \
             that pass between them have a different memory layout in each release. Fix: {}.",
            crate_label(&crate_dir, registry),
            env!("CARGO_PKG_VERSION"),
            if registry.is_some() {
                "use a version of the package made for this release of Hew"
            } else {
                "set the crate's `hew-cabi` dependency to this release and build again"
            }
        ));
    }
    built_library(&output.stdout, &cargo_toml).ok_or_else(|| {
        format!(
            "E_INVALID_NATIVE: [native] crate {} built no staticlib or cdylib; set \
             `crate-type` in its [lib] table",
            cargo_toml.display()
        )
    })
}

/// The version of a `hew-cabi` that Cargo compiled into the crate, when it is
/// from another release series than `hew`. A patch release keeps the layouts.
fn other_hew_cabi(messages: &[u8], hew: &str) -> Option<String> {
    let series = |version: &str| {
        version
            .splitn(3, '.')
            .take(2)
            .map(str::to_string)
            .collect::<Vec<_>>()
    };
    String::from_utf8_lossy(messages)
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .filter(|message| {
            message["reason"] == "compiler-artifact" && message["target"]["name"] == "hew_cabi"
        })
        // A package id ends in `#hew-cabi@0.15.0`, or `#0.15.0` when the
        // directory has the package's name.
        .filter_map(|message| {
            let version = message["package_id"].as_str()?.rsplit(['#', '@']).next()?;
            Some(version.to_string())
        })
        .find(|version| series(version) != series(hew))
}

/// The library file and target name from Cargo's JSON messages for the crate
/// whose manifest is `cargo_toml`.
fn built_library(messages: &[u8], cargo_toml: &Path) -> Option<(PathBuf, String)> {
    String::from_utf8_lossy(messages)
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .filter(|message| {
            message["reason"] == "compiler-artifact"
                && message["manifest_path"]
                    .as_str()
                    .is_some_and(|path| same_file(Path::new(path), cargo_toml))
        })
        .find_map(|message| {
            let crate_type = linkable_crate_type(&message["target"])?;
            let file = message["filenames"]
                .as_array()?
                .iter()
                .filter_map(serde_json::Value::as_str)
                .map(PathBuf::from)
                .find(|file| is_library_file(file, crate_type))?;
            let name = message["target"]["name"].as_str()?.to_string();
            Some((file, name))
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn crate_with_types(crate_types: &str) -> (tempfile::TempDir, HewManifest) {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("native/src")).unwrap();
        std::fs::write(
            dir.path().join("native/Cargo.toml"),
            format!(
                "[workspace]\n\n[package]\nname = \"p\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
                 [lib]\nname = \"p_native\"\ncrate-type = [{crate_types}]\n"
            ),
        )
        .unwrap();
        std::fs::write(dir.path().join("native/src/lib.rs"), "").unwrap();
        let manifest: HewManifest = toml::from_str(
            "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n[native]\ncrate = \"native\"\n",
        )
        .unwrap();
        (dir, manifest)
    }

    #[test]
    fn trimmed_coff_objects_are_reproducible_across_roots() {
        use object::{Object as _, ObjectSection as _};

        let dir = tempfile::tempdir().unwrap();
        let roots = [
            dir.path().join("first"),
            dir.path().join("a longer second root"),
        ];
        // The caller's working directory is deliberately outside either mapped
        // source root, as it can be for a dependency built from another package.
        let cwd = std::env::current_dir().unwrap();
        let cwd = cwd.to_string_lossy().replace('\\', "/");
        let sources = ["native/path.c", "native/path.cpp"];
        let manifest: HewManifest = toml::from_str(
            r#"[package]
name = "paths"
version = "0.1.0"
[native]
sources = ["native/path.c", "native/path.cpp"]
cflags = ["-gcodeview-command-line", "-mincremental-linker-compatible"]
cxxflags = ["-gcodeview-command-line", "-mincremental-linker-compatible"]
"#,
        )
        .unwrap();
        for root in &roots {
            std::fs::create_dir_all(root.join("native")).unwrap();
            for source in sources {
                std::fs::write(
                    root.join(source),
                    "const char *source_path = __FILE__; int answer(int n) { return n + 40; }\n",
                )
                .unwrap();
            }
        }
        for profile in ["-O0", "-O2"] {
            for trim in [false, true] {
                let mut objects = Vec::new();
                for root in &roots {
                    let mut paths = hew_compile::SourcePathPolicy::default();
                    if trim {
                        paths.insert(root, Path::new("."));
                    }
                    let _paths = paths.enter();
                    let toolchain = NativeToolchain {
                        target: "x86_64-pc-windows-msvc".to_string(),
                        lockfile: None,
                        os: NativeOs::Windows,
                        driver: "clang".to_string(),
                        flags: [
                            "-target",
                            "x86_64-pc-windows-msvc",
                            profile,
                            "-g",
                            "-fms-runtime-lib=dll",
                        ]
                        .map(str::to_string)
                        .to_vec(),
                        object_suffix: ".obj",
                    };
                    let built = build(root, &manifest, &toolchain).unwrap().unwrap();
                    let mut root_objects = Vec::new();
                    for (input, source) in built.inputs.iter().zip(sources) {
                        let bytes = std::fs::read(input).unwrap();
                        let object = object::File::parse(bytes.as_slice()).unwrap();
                        assert_eq!(object.format(), object::BinaryFormat::Coff);
                        let types = object.section_by_name(".debug$T").unwrap();
                        let types =
                            String::from_utf8_lossy(types.data().unwrap()).replace('\\', "/");
                        assert_eq!(
                            types.contains(&cwd),
                            !trim,
                            "{profile} {source}: raw compilation directory (trim={trim})"
                        );
                        if trim {
                            let symbols = object.section_by_name(".debug$S").unwrap();
                            let symbols = symbols.data().unwrap();
                            let object_name = format!("{source}.obj");
                            assert!(symbols
                                .windows(object_name.len())
                                .any(|s| s == object_name.as_bytes()));
                            assert_eq!(
                                u32::from_le_bytes(bytes[4..8].try_into().unwrap()),
                                0,
                                "COFF timestamp"
                            );
                        }
                        root_objects.push(bytes);
                    }
                    assert_eq!(root_objects.len(), sources.len());
                    objects.push(root_objects);
                }
                for (index, source) in sources.iter().enumerate() {
                    assert_eq!(
                        objects[0][index] == objects[1][index],
                        trim,
                        "{profile} {source}: COFF object bytes across roots (trim={trim})"
                    );
                }
            }
        }
    }

    #[test]
    fn crate_shape_requires_a_linkable_library() {
        for linkable in ["\"staticlib\"", "\"cdylib\"", "\"rlib\", \"staticlib\""] {
            let (dir, manifest) = crate_with_types(linkable);
            check_crate_shape(dir.path(), &manifest).unwrap_or_else(|e| panic!("{linkable}: {e}"));
        }
        let (dir, manifest) = crate_with_types("\"rlib\"");
        let error = check_crate_shape(dir.path(), &manifest).unwrap_err();
        assert!(error.starts_with("E_INVALID_NATIVE"), "{error}");
        assert!(error.contains("builds no linkable library"), "{error}");
        assert!(!dir.path().join("native/target").exists(), "metadata only");

        std::fs::remove_file(dir.path().join("native/Cargo.toml")).unwrap();
        let error = check_crate_shape(dir.path(), &manifest).unwrap_err();
        assert!(error.contains("has no Cargo.toml"), "{error}");
    }

    #[test]
    fn built_library_is_the_crate_s_own_linkable_artifact() {
        let dir = tempfile::tempdir().unwrap();
        let cargo_toml = dir.path().join("Cargo.toml");
        std::fs::write(&cargo_toml, "").unwrap();
        let other = dir.path().join("dep/Cargo.toml");
        let message = |manifest: &Path, name: &str, types: &[&str], files: &[&str]| {
            serde_json::json!({
                "reason": "compiler-artifact",
                "manifest_path": manifest,
                "target": { "name": name, "crate_types": types },
                "filenames": files,
            })
            .to_string()
        };
        let messages = [
            r#"{"reason":"build-script-executed"}"#.to_string(),
            message(&other, "dep", &["staticlib"], &["/t/libdep.a"]),
            message(
                &cargo_toml,
                "foo_native",
                &["rlib", "cdylib", "staticlib"],
                &[
                    "/t/libfoo_native.rlib",
                    "/t/foo_native.dll",
                    "/t/foo_native.dll.lib",
                    "/t/foo_native.lib",
                ],
            ),
        ]
        .join("\n");
        assert_eq!(
            built_library(messages.as_bytes(), &cargo_toml),
            Some((PathBuf::from("/t/foo_native.lib"), "foo_native".to_string()))
        );

        let cdylib = message(
            &cargo_toml,
            "foo_native",
            &["cdylib"],
            &["/t/foo_native.dll.lib", "/t/foo_native.dll"],
        );
        assert_eq!(
            built_library(cdylib.as_bytes(), &cargo_toml),
            Some((PathBuf::from("/t/foo_native.dll"), "foo_native".to_string()))
        );

        let rlib_only = message(
            &cargo_toml,
            "foo_native",
            &["rlib"],
            &["/t/libfoo_native.rlib"],
        );
        assert_eq!(built_library(rlib_only.as_bytes(), &cargo_toml), None);
    }

    #[test]
    fn rustc_identity_display_names_release_and_host() {
        let id = RustcIdentity {
            release: "1.82.0".to_string(),
            host: "x86_64-unknown-linux-gnu".to_string(),
        };
        assert_eq!(id.to_string(), "rustc 1.82.0 (x86_64-unknown-linux-gnu)");
    }

    #[test]
    fn rustc_identity_parses_verbose_output() {
        let text = "rustc 1.82.0 (f6e511eec 2024-10-15)\n\
                     binary: rustc\n\
                     commit-hash: f6e511eec5f43ba5e5e2b60eb1a35d4f1a35e97a\n\
                     commit-date: 2024-10-15\n\
                     host: x86_64-unknown-linux-gnu\n\
                     release: 1.82.0\n\
                     LLVM version: 19.1.1\n";
        let id = RustcIdentity::parse_verbose(text).expect("parses");
        assert_eq!(id.release, "1.82.0");
        assert_eq!(id.host, "x86_64-unknown-linux-gnu");
    }

    #[test]
    fn rustc_identity_parse_verbose_rejects_output_missing_fields() {
        assert!(RustcIdentity::parse_verbose("binary: rustc\n").is_none());
    }

    /// Every directory Cargo names in an object has a host-independent
    /// spelling, wherever the crate's workspace and dependencies live.
    #[test]
    fn cargo_paths_outside_the_package_have_stable_names() {
        let dir = tempfile::tempdir().unwrap();
        let write = |path: &str, text: &str| {
            let path = dir.path().join(path);
            std::fs::create_dir_all(path.join("src")).unwrap();
            std::fs::write(path.join("Cargo.toml"), text).unwrap();
            std::fs::write(path.join("src/lib.rs"), "").unwrap();
        };
        write(
            "repo",
            "[workspace]\nmembers = [\"package/native\"]\n\
             [package]\nname = \"repo\"\nversion = \"0.1.0\"\nedition = \"2021\"\n",
        );
        write(
            "repo/package/native",
            "[package]\nname = \"bridge\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [dependencies]\nfirst = { path = \"../../../first\" }\n",
        );
        write(
            "first",
            "[workspace]\n[package]\nname = \"first\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [dependencies]\nsecond = { path = \"../second\" }\n",
        );
        write(
            "second",
            "[workspace]\n[package]\nname = \"second\"\nversion = \"0.1.0\"\nedition = \"2021\"\n",
        );

        let root = dir.path().join("repo/package");
        let crate_dir = root.join("native");
        let mut paths = hew_compile::SourcePathPolicy::default();
        paths.insert(&root, Path::new("."));
        let cargo_home = dir.path().join("cargo-home");
        let policy = cargo_path_policy(
            &crate_dir,
            &crate_dir.join("Cargo.toml"),
            std::ffi::OsStr::new("rustc"),
            Some(&cargo_home),
            &paths,
        )
        .unwrap();

        for (path, display) in [
            (crate_dir.join("src/lib.rs"), "./native/src/lib.rs"),
            (dir.path().join("repo/src/lib.rs"), "/workspace/src/lib.rs"),
            (
                dir.path().join("first/src/lib.rs"),
                "/workspace/first/src/lib.rs",
            ),
            (
                dir.path().join("second/src/lib.rs"),
                "/workspace/second/src/lib.rs",
            ),
            (
                cargo_home.join("registry/src/dep/src/lib.rs"),
                "/cargo/registry/src/dep/src/lib.rs",
            ),
        ] {
            assert_eq!(policy.display(&path), Path::new(display));
        }
        let metadata = cargo_metadata(&crate_dir.join("Cargo.toml")).unwrap();
        let object = Path::new(metadata["build_directory"].as_str().unwrap()).join("deps/a.o");
        assert_eq!(policy.display(&object), Path::new("/target/deps/a.o"));
    }

    #[test]
    fn a_registry_crate_says_once_that_it_compiles() {
        let mut registry = CrateProgress::new(Some("acme.widget@1.0.0"));
        assert_eq!(registry.show("    Blocking waiting for file lock\n"), "");
        assert_eq!(
            registry.show("   Compiling cc v1.0.0\n"),
            "Compiling the Rust crate of acme.widget@1.0.0 (first use)\n"
        );
        assert_eq!(registry.show("   Compiling widget v1.0.0\n"), "");
        assert_eq!(registry.show("error: no\n"), "");
        assert_eq!(
            registry.held,
            "    Blocking waiting for file lock\n   Compiling cc v1.0.0\n   \
             Compiling widget v1.0.0\nerror: no\n"
        );

        let mut reused = CrateProgress::new(Some("acme.widget@1.0.0"));
        assert_eq!(reused.show("    Finished `release-lib` profile\n"), "");

        let mut own = CrateProgress::new(None);
        assert_eq!(
            own.show("   Compiling mine v1.0.0\n"),
            "   Compiling mine v1.0.0\n"
        );
    }

    /// The program waits for a file that only the first line's arrival
    /// creates, so output held back until it ends would never let it end.
    #[cfg(unix)]
    #[test]
    fn progress_is_shown_while_the_command_runs() {
        let dir = tempfile::tempdir().unwrap();
        let seen = dir.path().join("seen");
        let mut command = Command::new("sh");
        command
            .args([
                "-c",
                "echo first >&2; tries=0; while [ ! -e \"$1\" ]; do \
                 tries=$((tries + 1)); [ $tries -lt 600 ] || exit 1; sleep 0.05; done; \
                 echo message; echo last >&2",
                "sh",
            ])
            .arg(&seen);
        let mut lines = Vec::new();
        let output = output_showing_progress(&mut command, |line| {
            std::fs::write(&seen, "").unwrap();
            lines.push(line.to_string());
        })
        .unwrap();
        assert!(output.status.success());
        assert_eq!(output.stdout, b"message\n");
        assert_eq!(lines, ["first\n", "last\n"]);
    }

    #[test]
    fn build_rust_crate_refuses_mismatched_rustc() {
        let dir = tempfile::tempdir().unwrap();
        let native_dir = dir.path().join("native");
        std::fs::create_dir_all(&native_dir).unwrap();
        std::fs::write(
            native_dir.join("Cargo.toml"),
            "[package]\nname = \"p_native\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [lib]\ncrate-type = [\"staticlib\"]\n",
        )
        .unwrap();

        let mismatching = RustcIdentity {
            release: "0.0.0-does-not-exist".to_string(),
            host: "nowhere".to_string(),
        };
        let rust = RustCrate { dir: "native" };
        let error = build_rust_crate(
            dir.path(),
            &rust,
            &mismatching,
            &embedded_rustc_identity().host,
            &hew_compile::SourcePathPolicy::default(),
            None,
        )
        .unwrap_err();

        assert!(
            error.contains("E_NATIVE_TOOLCHAIN"),
            "must carry the toolchain-mismatch code: {error}"
        );
        assert!(
            error.contains("0.0.0-does-not-exist"),
            "must name the expected (libhew.a) rustc: {error}"
        );
        assert!(
            !error.contains("cargo build failed"),
            "must fail before ever invoking cargo: {error}"
        );
    }

    /// The stand-in `hew-cabi` is a path dependency, in a directory of its own
    /// name and in another, which Cargo spells differently.
    #[test]
    fn a_crate_with_the_hew_cabi_of_another_release_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let write = |path: &str, text: &str| {
            let path = dir.path().join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        };
        let ours = env!("CARGO_PKG_VERSION");
        let series = ours.splitn(3, '.').take(2).collect::<Vec<_>>().join(".");
        for (name, version, accepted) in [
            ("hew-cabi", "0.1.0", false),
            ("elsewhere", "0.1.0", false),
            ("hew-cabi", ours, true),
            ("elsewhere", &format!("{series}.99"), true),
        ] {
            write(
                &format!("{name}/Cargo.toml"),
                &format!(
                    "[package]\nname = \"hew-cabi\"\nversion = \"{version}\"\nedition = \"2021\"\n"
                ),
            );
            write(&format!("{name}/src/lib.rs"), "");
            write(
                "native/Cargo.toml",
                &format!(
                    "[workspace]\n\n[package]\nname = \"p_native\"\nversion = \"0.1.0\"\n\
                     edition = \"2021\"\n[lib]\ncrate-type = [\"staticlib\"]\n\
                     [dependencies]\nhew-cabi = {{ path = \"../{name}\" }}\n"
                ),
            );
            write("native/src/lib.rs", "");
            let expected = embedded_rustc_identity();
            let built = build_rust_crate(
                dir.path(),
                &RustCrate { dir: "native" },
                &expected,
                &expected.host,
                &hew_compile::SourcePathPolicy::default(),
                None,
            );
            match built {
                Ok(_) => assert!(accepted, "{name} {version} was accepted"),
                Err(error) => {
                    assert!(!accepted, "{name} {version}: {error}");
                    assert!(error.contains("E_NATIVE_ABI"), "{error}");
                    assert!(error.contains(version), "{error}");
                }
            }
        }
    }

    /// The stand-in for a rustup proxy fails when another one is running, as
    /// two installs of one toolchain do.
    #[cfg(unix)]
    #[test]
    fn toolchain_queries_from_parallel_builds_run_one_at_a_time() {
        let dir = tempfile::tempdir().unwrap();
        let lock = dir.path().join("home/rustup");
        let installing = dir.path().join("installing");
        std::thread::scope(|scope| {
            let queries: Vec<_> = (0..8)
                .map(|_| {
                    scope.spawn(|| {
                        let mut query = Command::new("sh");
                        query
                            .args(["-c", "mkdir \"$0\" && sleep 0.05 && rmdir \"$0\""])
                            .arg(&installing);
                        rustup_output_locked(&mut query, &lock).unwrap()
                    })
                })
                .collect();
            for query in queries {
                let output = query.join().unwrap();
                assert!(output.status.success(), "{output:?}");
            }
        });
    }

    #[test]
    fn a_registry_crate_refuses_a_mismatched_rustc_with_a_fix_outside_its_source() {
        let dir = tempfile::tempdir().unwrap();
        let source = dir.path().join("source");
        std::fs::create_dir_all(&source).unwrap();
        std::fs::write(source.join("Cargo.toml"), "[package]\nname = \"p\"\n").unwrap();
        let registry = RegistryCrate {
            package: "acme.widget@1.0.0".to_string(),
            source,
            target_dir: dir.path().join("target"),
            _lock: crate::atomic_fs::lock_exclusive(&dir.path().join("build")).unwrap(),
        };
        let error = build_rust_crate(
            &registry.source,
            &RustCrate { dir: "." },
            &RustcIdentity {
                release: "0.0.0".to_string(),
                host: "nowhere".to_string(),
            },
            &embedded_rustc_identity().host,
            &hew_compile::SourcePathPolicy::default(),
            Some(&registry),
        )
        .unwrap_err();
        assert!(
            error.contains("Rust crate of `acme.widget@1.0.0`"),
            "{error}"
        );
        assert!(error.contains("`RUSTUP_TOOLCHAIN=0.0.0`"), "{error}");
        assert!(
            !error.contains(&dir.path().display().to_string()),
            "{error}"
        );
    }

    #[test]
    fn depfile_prerequisites_keep_escaped_spaces_and_drive_letters() {
        let deps =
            parse_depfile("out/a.o: src/a.c include/my\\ header.h \\\n  C:\\sdk\\x.h cost$$.h\n");
        assert_eq!(
            deps,
            [
                PathBuf::from("src/a.c"),
                PathBuf::from("include/my header.h"),
                PathBuf::from("C:\\sdk\\x.h"),
                PathBuf::from("cost$.h"),
            ]
        );
    }

    #[test]
    fn only_the_hew_namespace_may_define_runtime_symbols() {
        for exempt in ["hew", "hew.db.sqlite", "hew::testffi"] {
            assert!(in_runtime_namespace(exempt), "{exempt}");
        }
        for reserved in ["acme.hew", "hewn.x", "hewlett", "std.net"] {
            assert!(!in_runtime_namespace(reserved), "{reserved}");
        }
    }

    #[test]
    fn suggested_prefix_comes_from_the_package_name() {
        assert_eq!(symbol_prefix("meshcore.roles"), "meshcore_roles_");
        assert_eq!(symbol_prefix("acme-tls"), "acme_tls_");
        assert_eq!(symbol_prefix("..."), "pkg_");
    }

    #[test]
    fn pkg_config_output_splits_on_unescaped_whitespace() {
        assert_eq!(
            split_flags("-I/opt/my\\ sdk/include -DX=1\n"),
            ["-I/opt/my sdk/include", "-DX=1"]
        );
    }

    #[cfg(unix)]
    #[test]
    fn object_dir_uses_temp_dir_for_read_only_package() {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = tempfile::tempdir().unwrap();
        let inputs = NativeInputs::default();
        let sources = SourceSet {
            root: dir.path(),
            package: "calc",
            inputs: &inputs,
            pkg_cflags: &[],
        };
        let locked = std::fs::Permissions::from_mode(0o555);
        let open = std::fs::Permissions::from_mode(0o755);
        std::fs::set_permissions(dir.path(), locked).unwrap();
        if std::fs::create_dir(dir.path().join("probe")).is_ok() {
            // Running as a user the mode does not bind (root): skip mode check.
            std::fs::set_permissions(dir.path(), open).unwrap();
            return;
        }
        let resolved = sources.object_dir("key");
        std::fs::set_permissions(dir.path(), open).unwrap();
        assert_eq!(
            resolved.unwrap(),
            std::env::temp_dir().join("runtime/hew-native").join("key")
        );
        assert!(!dir.path().join("target").exists());
    }

    #[test]
    fn object_dir_reports_non_permission_errors_for_the_real_path() {
        let dir = tempfile::tempdir().unwrap();
        // A regular file at `target` triggers a non-permission error even as root.
        std::fs::write(dir.path().join("target"), "not a directory").unwrap();
        let inputs = NativeInputs::default();
        let sources = SourceSet {
            root: dir.path(),
            package: "calc",
            inputs: &inputs,
            pkg_cflags: &[],
        };
        let expected_path = dir.path().join("target").join("native").join("key");
        let error = sources.object_dir("key").unwrap_err();
        assert!(error.contains("E_NATIVE_COMPILE"), "{error}");
        assert!(
            error.contains(&expected_path.display().to_string()),
            "{error}"
        );
        assert!(!error.contains("hew-native"), "{error}");
    }
}
