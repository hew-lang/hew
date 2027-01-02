//! The `[native]` section of `hew.toml`: the native code behind a package's
//! `extern "C"` functions.
//!
//! One table describes every native input a package brings to the final link:
//!
//! - a Rust crate (`crate`), built by Cargo, whose library name and crate
//!   type come from its own `Cargo.toml`;
//! - C, C++ and assembly `sources`, compiled by the C driver Hew links with,
//!   with their `include-dirs`, `defines`, `cflags`, `cxxflags` and `asflags`;
//! - system libraries, discovered with `pkg-config` or named directly with
//!   `link-libs` and `lib-dirs`.
//!
//! `[native.linux]`, `[native.macos]`, `[native.freebsd]` and
//! `[native.windows]` add C inputs and system libraries for one target
//! operating system; they extend the base table and never replace it.

use std::path::{Component, Path, PathBuf};

use serde::{Deserialize, Serialize};

/// File extensions compiled as C or C++. Assembly is case-sensitive: `.s`/`.S`.
const C_EXTENSIONS: &[&str] = &["c"];
const CXX_EXTENSIONS: &[&str] = &["cc", "cpp", "cxx"];

/// The operating system a native build targets. Selects the per-OS table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeOs {
    Linux,
    Macos,
    FreeBsd,
    Windows,
}

/// The language a native source file is compiled as.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceLanguage {
    C,
    Cxx,
    Assembly,
    AssemblyWithCpp,
}

impl SourceLanguage {
    /// The language of `path`, from its extension; `None` when Hew does not
    /// compile files of that kind.
    #[must_use]
    pub fn of(path: &str) -> Option<Self> {
        let extension = Path::new(path).extension()?.to_str()?;
        if C_EXTENSIONS.contains(&extension) {
            Some(Self::C)
        } else if CXX_EXTENSIONS.contains(&extension) {
            Some(Self::Cxx)
        } else if extension == "s" {
            Some(Self::Assembly)
        } else if extension == "S" {
            Some(Self::AssemblyWithCpp)
        } else {
            None
        }
    }
}

/// C/C++/assembly inputs and system libraries. The base `[native]` table carries one
/// set; each `[native.<os>]` table carries another, appended for that OS.
#[derive(Debug, Clone, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct NativeInputs {
    /// C, C++ and assembly source files, relative to `hew.toml`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub sources: Vec<String>,
    /// Header search directories for `sources`, relative to `hew.toml`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub include_dirs: Vec<String>,
    /// Preprocessor definitions: `NAME` or `NAME=VALUE`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub defines: Vec<String>,
    /// Extra driver flags for C sources (for example `-std=c11`).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub cflags: Vec<String>,
    /// Extra driver flags for C++ sources (for example `-std=c++17`).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub cxxflags: Vec<String>,
    /// Extra driver flags for assembly sources.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub asflags: Vec<String>,
    /// `pkg-config` packages whose compile flags apply to `sources` and whose
    /// libraries join the final link.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub pkg_config: Vec<String>,
    /// System libraries by name (`crypto` links `-lcrypto` or `crypto.lib`),
    /// or library files by path.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub link_libs: Vec<String>,
    /// Library search directories: absolute, or relative to `hew.toml`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub lib_dirs: Vec<String>,
}

impl NativeInputs {
    fn is_empty(&self) -> bool {
        *self == Self::default()
    }

    fn extend(&mut self, other: &Self) {
        self.sources.extend_from_slice(&other.sources);
        self.include_dirs.extend_from_slice(&other.include_dirs);
        self.defines.extend_from_slice(&other.defines);
        self.cflags.extend_from_slice(&other.cflags);
        self.cxxflags.extend_from_slice(&other.cxxflags);
        self.asflags.extend_from_slice(&other.asflags);
        self.pkg_config.extend_from_slice(&other.pkg_config);
        self.link_libs.extend_from_slice(&other.link_libs);
        self.lib_dirs.extend_from_slice(&other.lib_dirs);
    }

    fn validate(&self, table: &str) -> Result<(), String> {
        for source in &self.sources {
            package_relative(table, "sources", source)?;
            if SourceLanguage::of(source).is_none() {
                return Err(format!(
                    "{table} sources entry \"{source}\" is not a C, C++ or assembly file \
                     (expected .c, .cc, .cpp, .cxx, .s or .S)"
                ));
            }
        }
        for dir in &self.include_dirs {
            package_relative(table, "include-dirs", dir)?;
        }
        for define in &self.defines {
            let name = define.split_once('=').map_or(define.as_str(), |(n, _)| n);
            if !is_c_identifier(name) {
                return Err(format!(
                    "{table} defines entry \"{define}\" must be NAME or NAME=VALUE, \
                     where NAME is a C identifier"
                ));
            }
        }
        for (field, flags) in [
            ("cflags", &self.cflags),
            ("cxxflags", &self.cxxflags),
            ("asflags", &self.asflags),
        ] {
            validate_driver_flags(table, field, flags)?;
        }
        for name in &self.pkg_config {
            if !is_pkg_config_name(name) {
                return Err(format!(
                    "{table} pkg-config entry \"{name}\" must be one pkg-config package name"
                ));
            }
        }
        for lib in &self.link_libs {
            validate_link_lib(table, lib)?;
        }
        for dir in &self.lib_dirs {
            if !is_absolute_anywhere(dir) {
                package_relative(table, "lib-dirs", dir)?;
            }
        }
        Ok(())
    }
}

/// Refuse a source listed twice (`a.c` and `./a.c` are the same file): both
/// entries compile to one object path and link as duplicate definitions.
fn refuse_duplicate_sources(table: &str, sources: &[String]) -> Result<(), String> {
    let mut seen = std::collections::BTreeSet::new();
    for source in sources {
        let normal: PathBuf = Path::new(source)
            .components()
            .filter(|component| !matches!(component, Component::CurDir))
            .collect();
        if !seen.insert(normal) {
            return Err(format!(
                "{table} sources lists \"{source}\" more than once; list each file once"
            ));
        }
    }
    Ok(())
}

/// A `link-libs` entry: a library name or a path to a library file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LinkLib<'a> {
    /// Linked by name through the library search path.
    Name(&'a str),
    /// A library file, absolute or relative to `hew.toml`.
    Path(&'a str),
}

impl<'a> LinkLib<'a> {
    /// Classify an already-validated `link-libs` entry: anything containing a
    /// path separator is a file path.
    #[must_use]
    pub fn of(entry: &'a str) -> Self {
        if entry.contains('/') || entry.contains('\\') {
            Self::Path(entry)
        } else {
            Self::Name(entry)
        }
    }
}

/// `-f` flags that a package may set, each also in its `-fno-` form.
const CODE_GENERATION_FLAGS: &[&str] = &[
    "PIC",
    "PIE",
    "associative-math",
    "asynchronous-unwind-tables",
    "blocks",
    "builtin",
    "char8_t",
    "common",
    "coroutines",
    "cx-limited-range",
    "data-sections",
    "delete-null-pointer-checks",
    "exceptions",
    "fast-math",
    "finite-math-only",
    "freestanding",
    "function-sections",
    "gnu89-inline",
    "honor-infinities",
    "honor-nans",
    "hosted",
    "inline",
    "inline-functions",
    "jump-tables",
    "lto",
    "math-errno",
    "merge-all-constants",
    "ms-compatibility",
    "ms-extensions",
    "non-call-exceptions",
    "objc-arc",
    "omit-frame-pointer",
    "openmp",
    "openmp-simd",
    "optimize-sibling-calls",
    "permissive",
    "pic",
    "pie",
    "plt",
    "reciprocal-math",
    "rounding-math",
    "rtti",
    "semantic-interposition",
    "short-enums",
    "signaling-nans",
    "signed-char",
    "signed-zeros",
    "sized-deallocation",
    "slp-vectorize",
    "stack-clash-protection",
    "stack-protector",
    "stack-protector-all",
    "stack-protector-strong",
    "strict-aliasing",
    "strict-enums",
    "strict-overflow",
    "threadsafe-statics",
    "trapping-math",
    "trapv",
    "tree-vectorize",
    "unroll-loops",
    "unsafe-math-optimizations",
    "unsigned-char",
    "unwind-tables",
    "vectorize",
    "visibility-inlines-hidden",
    "wrapv",
    "zero-initialized-in-bss",
];

/// `-f<name>=<value>` flags that a package may set.
const CODE_GENERATION_SETTINGS: &[&str] = &[
    "cf-protection",
    "constexpr-depth",
    "constexpr-steps",
    "excess-precision",
    "fp-contract",
    "inline-limit",
    "lto",
    "openmp",
    "strict-flex-arrays",
    "tls-model",
    "trivial-auto-var-init",
    "visibility",
];

/// Refuse every driver flag that is not known to only affect how the
/// package's own sources compile. An installed package's flags reach the
/// driver of whoever builds it, and a driver has flags that load code, run
/// other programs or write other files.
fn validate_driver_flags(table: &str, field: &str, flags: &[String]) -> Result<(), String> {
    let refuse = |flag: &str| {
        let hint = if flag.starts_with("-l") || flag.starts_with("-L") || flag.starts_with("-Wl,") {
            "; name libraries in link-libs and their directories in lib-dirs"
        } else {
            ""
        };
        Err(format!(
            "{table} {field} entry \"{flag}\" is not allowed in package native flags{hint}"
        ))
    };
    let mut flags = flags.iter().map(String::as_str);
    while let Some(flag) = flags.next() {
        if flag.trim().is_empty() {
            return Err(format!("{table} {field} entries must not be empty"));
        }
        // These flags take their value joined or as the next entry.
        let valued = ["-isystem", "-iquote", "-I", "-D", "-U", "-x"]
            .into_iter()
            .find_map(|name| flag.strip_prefix(name).map(|joined| (name, joined)));
        let Some((name, joined)) = valued else {
            if !is_plain_driver_flag(flag) {
                return refuse(flag);
            }
            continue;
        };
        let value = if joined.is_empty() {
            flags
                .next()
                .ok_or_else(|| format!("{table} {field} entry \"{flag}\" needs a value"))?
        } else {
            joined
        };
        let allowed = match name {
            "-D" => is_c_identifier(value.split_once('=').map_or(value, |(name, _)| name)),
            "-U" => is_c_identifier(value),
            "-x" => field == "asflags" && matches!(value, "assembler" | "assembler-with-cpp"),
            // The driver reads `@file` as more flags. Some flags take the next
            // entry as their value, so a value that is itself a flag could
            // leave the driver to read the entry after it as one.
            _ if value.starts_with(['-', '@']) => false,
            _ if is_absolute_anywhere(value) => true,
            _ => {
                package_relative(table, field, value)?;
                true
            }
        };
        if !allowed {
            return refuse(&if joined.is_empty() {
                format!("{flag} {value}")
            } else {
                flag.to_string()
            });
        }
    }
    Ok(())
}

/// Whether `flag` is one complete, allowed driver flag.
fn is_plain_driver_flag(flag: &str) -> bool {
    let word = |text: &str, punctuation: &str| {
        text.chars()
            .all(|c| c.is_ascii_alphanumeric() || punctuation.contains(c))
    };
    if matches!(
        flag,
        "-w" | "-ansi"
            | "-pedantic"
            | "-pedantic-errors"
            | "-pthread"
            | "-ObjC"
            | "-ObjC++"
            | "-Wa,--noexecstack"
    ) {
        return true;
    }
    if let Some(standard) = flag.strip_prefix("-std=") {
        return !standard.is_empty() && word(standard, "+:");
    }
    if let Some(library) = flag.strip_prefix("-stdlib=") {
        return !library.is_empty() && word(library, "+");
    }
    if let Some(level) = flag.strip_prefix("-O") {
        return word(level, "");
    }
    // Neither a warning nor a debug or machine flag needs a path or a list,
    // which leaves out `-Wl,`, `-Wp,` and `-Wa,`.
    if let Some(warning) = flag.strip_prefix("-W") {
        return word(warning, "-+=_#");
    }
    if let Some(debug) = flag.strip_prefix("-g") {
        return !debug.starts_with("cc") && !debug.starts_with("en-") && word(debug, "-=_");
    }
    if let Some(machine) = flag.strip_prefix("-m") {
        let takes_next_entry = ["llvm", "mlir", "odule", "thread-model"]
            .iter()
            .any(|name| machine.starts_with(name));
        return !machine.is_empty() && !takes_next_entry && word(machine, "-+=._");
    }
    let Some(setting) = flag.strip_prefix("-f") else {
        return false;
    };
    match setting.split_once('=') {
        Some((name, value)) => CODE_GENERATION_SETTINGS.contains(&name) && word(value, "-"),
        None => CODE_GENERATION_FLAGS.contains(&setting.strip_prefix("no-").unwrap_or(setting)),
    }
}

/// Whether `name` can only be the name of a `pkg-config` package. pkg-config
/// also takes the path of a `.pc` file, which would let a package bring its own.
fn is_pkg_config_name(name: &str) -> bool {
    !name.is_empty()
        && !name.starts_with('-')
        && !Path::new(name)
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("pc"))
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "+-._".contains(c))
}

fn validate_link_lib(table: &str, lib: &str) -> Result<(), String> {
    if lib.is_empty() || lib.contains(char::is_whitespace) {
        return Err(format!(
            "{table} link-libs entry \"{lib}\" must be a library name or a library file path"
        ));
    }
    if let Some(name) = lib.strip_prefix("-l") {
        return Err(format!(
            "{table} link-libs entry \"{lib}\" is a linker flag; write the library name \
             (\"{name}\") instead"
        ));
    }
    if lib.starts_with('-') {
        return Err(format!(
            "{table} link-libs entry \"{lib}\" is a linker flag; link-libs names libraries"
        ));
    }
    match LinkLib::of(lib) {
        LinkLib::Path(path) if !is_absolute_anywhere(path) => {
            package_relative(table, "link-libs", path)
        }
        LinkLib::Path(_) | LinkLib::Name(_) => Ok(()),
    }
}

/// Whether `path` is absolute on the host it is meant for: a Unix root
/// (`/usr/lib`) or a Windows drive (`C:/OpenSSL/lib`). A manifest is checked
/// the same way on every host, so `[native.windows]` paths validate on Linux.
fn is_absolute_anywhere(path: &str) -> bool {
    let bytes = path.as_bytes();
    path.starts_with('/')
        || (bytes.len() >= 3
            && bytes[0].is_ascii_alphabetic()
            && bytes[1] == b':'
            && matches!(bytes[2], b'/' | b'\\'))
}

/// Refuse a path that is absolute, climbs out of the package or uses `\`: a
/// published package carries only files below its own `hew.toml`, spelled
/// the same on every host.
fn package_relative(table: &str, field: &str, path: &str) -> Result<(), String> {
    if path.is_empty() {
        return Err(format!("{table} {field} entries must not be empty"));
    }
    if path.contains('\\') {
        return Err(format!(
            "{table} {field} entry \"{path}\" uses `\\`; write package paths with `/`"
        ));
    }
    let escapes = Path::new(path).components().any(|component| {
        matches!(
            component,
            Component::ParentDir | Component::RootDir | Component::Prefix(_)
        )
    });
    // `C:/x` is a drive path on Windows but a plain relative path elsewhere;
    // refuse it on every host so a manifest means the same thing everywhere.
    let drive = path.as_bytes().get(1) == Some(&b':');
    if escapes || drive {
        return Err(format!(
            "{table} {field} entry \"{path}\" must be a path inside the package, \
             relative to hew.toml"
        ));
    }
    Ok(())
}

fn is_c_identifier(name: &str) -> bool {
    let mut chars = name.chars();
    chars
        .next()
        .is_some_and(|first| first.is_ascii_alphabetic() || first == '_')
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// A `[native]` Rust crate. Cargo owns its library name and crate type; the
/// build reads both from Cargo's output.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RustCrate<'a> {
    /// Crate directory, relative to `hew.toml`.
    pub dir: &'a str,
}

/// `[native]` — the native code that backs this package's `extern` functions.
/// `hew build` and `hew run` build it and link it into every program that
/// compiles the package, so neither the package nor its consumers pass
/// `--link-lib`.
///
/// The C fields repeat [`NativeInputs`] because serde cannot combine
/// `flatten` with `deny_unknown_fields`; [`NativeLib::inputs_for`] is the one
/// reader of both.
#[derive(Debug, Clone, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct NativeLib {
    /// Rust crate directory, relative to `hew.toml`; its presence is what
    /// declares a Rust crate.
    #[serde(rename = "crate", default, skip_serializing_if = "Option::is_none")]
    pub crate_dir: Option<String>,
    /// See [`NativeInputs::sources`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub sources: Vec<String>,
    /// See [`NativeInputs::include_dirs`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub include_dirs: Vec<String>,
    /// See [`NativeInputs::defines`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub defines: Vec<String>,
    /// See [`NativeInputs::cflags`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub cflags: Vec<String>,
    /// See [`NativeInputs::cxxflags`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub cxxflags: Vec<String>,
    /// See [`NativeInputs::asflags`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub asflags: Vec<String>,
    /// See [`NativeInputs::pkg_config`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub pkg_config: Vec<String>,
    /// See [`NativeInputs::link_libs`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub link_libs: Vec<String>,
    /// See [`NativeInputs::lib_dirs`].
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub lib_dirs: Vec<String>,
    /// `[native.linux]` additions.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub linux: Option<NativeInputs>,
    /// `[native.macos]` additions.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub macos: Option<NativeInputs>,
    /// `[native.freebsd]` additions.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub freebsd: Option<NativeInputs>,
    /// `[native.windows]` additions.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub windows: Option<NativeInputs>,
}

impl NativeLib {
    /// The Rust crate this section declares, if any.
    #[must_use]
    pub fn rust_crate(&self) -> Option<RustCrate<'_>> {
        self.crate_dir.as_deref().map(|dir| RustCrate { dir })
    }

    /// The C inputs and system libraries for `os`: the base table followed by
    /// that OS's table.
    #[must_use]
    pub fn inputs_for(&self, os: NativeOs) -> NativeInputs {
        let mut inputs = self.base();
        if let Some(extra) = self.os_table(os) {
            inputs.extend(extra);
        }
        inputs
    }

    fn base(&self) -> NativeInputs {
        NativeInputs {
            sources: self.sources.clone(),
            include_dirs: self.include_dirs.clone(),
            defines: self.defines.clone(),
            cflags: self.cflags.clone(),
            cxxflags: self.cxxflags.clone(),
            asflags: self.asflags.clone(),
            pkg_config: self.pkg_config.clone(),
            link_libs: self.link_libs.clone(),
            lib_dirs: self.lib_dirs.clone(),
        }
    }

    fn os_table(&self, os: NativeOs) -> Option<&NativeInputs> {
        match os {
            NativeOs::Linux => self.linux.as_ref(),
            NativeOs::Macos => self.macos.as_ref(),
            NativeOs::FreeBsd => self.freebsd.as_ref(),
            NativeOs::Windows => self.windows.as_ref(),
        }
    }

    fn os_tables(&self) -> [(&'static str, Option<&NativeInputs>); 4] {
        [
            ("[native.linux]", self.linux.as_ref()),
            ("[native.macos]", self.macos.as_ref()),
            ("[native.freebsd]", self.freebsd.as_ref()),
            ("[native.windows]", self.windows.as_ref()),
        ]
    }

    /// Check the section's shape. Paths are checked for form only; whether a
    /// file exists is a build-time question.
    ///
    /// # Errors
    ///
    /// Returns the diagnostic text for the first malformed entry.
    pub fn validate(&self) -> Result<(), String> {
        if let Some(dir) = &self.crate_dir {
            package_relative("[native]", "crate", dir)?;
        }
        let base = self.base();
        let tables = self.os_tables();
        if self.crate_dir.is_none()
            && base.is_empty()
            && tables
                .iter()
                .all(|(_, table)| table.is_none_or(NativeInputs::is_empty))
        {
            return Err(
                "[native] declares nothing: add a Rust crate (`crate`), C or C++ \
                 `sources`, or system libraries (`pkg-config`, `link-libs`)"
                    .to_string(),
            );
        }
        base.validate("[native]")?;
        refuse_duplicate_sources("[native]", &base.sources)?;
        for (name, table) in tables {
            if let Some(table) = table {
                table.validate(name)?;
                // An OS table adds to the base, so a source listed in both
                // compiles to one object twice.
                let mut combined = base.sources.clone();
                combined.extend_from_slice(&table.sources);
                refuse_duplicate_sources(name, &combined)?;
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(text: &str) -> Result<NativeLib, String> {
        let native: NativeLib = toml::from_str(text).map_err(|e| e.to_string())?;
        native.validate()?;
        Ok(native)
    }

    #[test]
    fn crate_declares_the_rust_crate() {
        let native = parse("crate = \".\"\n").unwrap();
        assert_eq!(native.rust_crate(), Some(RustCrate { dir: "." }));
        let c_only = parse("sources = [\"src/a.c\"]\n").unwrap();
        assert_eq!(c_only.rust_crate(), None);
    }

    #[test]
    fn os_table_extends_the_base_inputs() {
        let native = parse(
            "sources = [\"src/a.c\"]\nlink-libs = [\"m\"]\n\
             [windows]\nlink-libs = [\"ws2_32\"]\ndefines = [\"WIN=1\"]\n",
        )
        .unwrap();
        let windows = native.inputs_for(NativeOs::Windows);
        assert_eq!(windows.sources, ["src/a.c"]);
        assert_eq!(windows.link_libs, ["m", "ws2_32"]);
        assert_eq!(windows.defines, ["WIN=1"]);
        assert_eq!(native.inputs_for(NativeOs::Linux).link_libs, ["m"]);
    }

    #[test]
    fn malformed_entries_are_refused_with_the_field_named() {
        for (text, expected) in [
            ("", "declares nothing"),
            (
                "crate = \"../shared\"\n",
                "[native] crate entry \"../shared\"",
            ),
            ("lib = \"x\"\ncrate = \".\"\n", "unknown field `lib`"),
            (
                "kind = \"staticlib\"\ncrate = \".\"\n",
                "unknown field `kind`",
            ),
            (
                "sources = [\"src/a.rs\"]\n",
                "not a C, C++ or assembly file",
            ),
            ("sources = [\"../shared/a.c\"]\n", "inside the package"),
            ("sources = [\"/abs/a.c\"]\n", "inside the package"),
            ("sources = [\"C:/abs/a.c\"]\n", "inside the package"),
            (
                "include-dirs = [\"src\\\\inc\"]\n",
                "write package paths with `/`",
            ),
            (
                "defines = [\"1BAD\"]\nsources = [\"a.c\"]\n",
                "C identifier",
            ),
            (
                "link-libs = [\"-lcrypto\"]\n",
                "write the library name (\"crypto\")",
            ),
            ("link-libs = [\"-Wl,--as-needed\"]\n", "linker flag"),
            (
                "pkg-config = [\"lib curl\"]\n",
                "one pkg-config package name",
            ),
            (
                "[linux]\nsources = [\"../a.c\"]\n",
                "[native.linux] sources",
            ),
            (
                "sources = [\"a.c\", \"./a.c\"]\n",
                "[native] sources lists \"./a.c\" more than once",
            ),
            (
                "sources = [\"a.c\"]\n[linux]\nsources = [\"a.c\"]\n",
                "[native.linux] sources lists \"a.c\" more than once",
            ),
            ("cflags = [\"@evil.rsp\"]\n", "not allowed"),
            ("cflags = [\"-B/tmp/bin\"]\n", "not allowed"),
            ("cflags = [\"-specs=/tmp/evil.spec\"]\n", "not allowed"),
            ("cxxflags = [\"-Wl,--as-needed\"]\n", "not allowed"),
            ("cflags = [\"-Xlinker\"]\n", "not allowed"),
            ("asflags = [\"-fplugin=/tmp/evil.so\"]\n", "not allowed"),
            ("cflags = [\"-wrapper\"]\n", "not allowed"),
            ("cflags = [\"-Xclang\"]\n", "not allowed"),
            ("cflags = [\"-o\"]\n", "not allowed"),
            ("cflags = [\"-o/tmp/evil\"]\n", "not allowed"),
            ("cxxflags = [\"-oout.o\"]\n", "not allowed"),
            ("cxxflags = [\"-L/opt/lib\"]\n", "lib-dirs"),
            ("cflags = [\"-D\"]\n", "needs a value"),
            ("cflags = [\"-I\", \"../other\"]\n", "inside the package"),
            (
                "pkg-config = [\"native/foo.pc\"]\n",
                "one pkg-config package name",
            ),
            ("pkg-config = [\"foo.pc\"]\n", "one pkg-config package name"),
        ] {
            let error = parse(text).expect_err(text);
            assert!(error.contains(expected), "{text:?}: {error}");
        }
    }

    #[test]
    fn driver_flags_are_allowed_by_name() {
        let check = |flags: &[&str]| {
            let flags: Vec<_> = flags.iter().map(ToString::to_string).collect();
            validate_driver_flags("[native]", "cflags", &flags)
        };
        for allowed in [
            &["-O0"][..],
            &["-Os"],
            &["-O"],
            &["-g"],
            &["-ggdb3"],
            &["-gcodeview-command-line"],
            &["-gsplit-dwarf"],
            &["-w"],
            &["-Wall"],
            &["-Wno-error=format"],
            &["-Wframe-larger-than=1024"],
            &["-Wc++11-extensions"],
            &["-Wa,--noexecstack"],
            &["-pedantic"],
            &["-pthread"],
            &["-std=gnu++20"],
            &["-std=iso9899:2011"],
            &["-stdlib=libc++"],
            &["-DNAME"],
            &["-DNAME=\"a, b\""],
            &["-D", "NAME=1"],
            &["-UNDEBUG"],
            &["-Iinclude"],
            &["-I", "vendor/include"],
            &["-isystem", "/opt/include"],
            &["-fPIC"],
            &["-fcommon"],
            &["-fno-exceptions"],
            &["-fvisibility=hidden"],
            &["-ffp-contract=off"],
            &["-march=x86-64-v3"],
            &["-msse4.2"],
            &["-mincremental-linker-compatible"],
        ] {
            assert_eq!(check(allowed), Ok(()), "{allowed:?}");
        }
        for refused in [
            &["include/a.c"][..],
            &["-Wl,-z,now"],
            &["-Wp,-MD"],
            &["-Wa,-I,x"],
            &["-gcc-toolchain"],
            &["-mllvm"],
            &["-mllvm=-x"],
            &["-fpass-plugin=x.so"],
            &["-fuse-ld=./ld"],
            &["-fprofile-generate=x"],
            &["-fno-plugin"],
            &["-ffile-prefix-map=a=b"],
            &["--sysroot=x"],
            &["--config=x"],
            &["--config", "x"],
            &["-include", "x.h"],
            &["-imacros", "x.h"],
            &["-resource-dir", "x"],
            &["-ivfsoverlay", "x"],
            &["-save-temps"],
            &["-MF", "x"],
            &["-dumpdir", "x"],
            &["-x", "c++"],
            &["-Dx y=1"],
            &["-U", "-B."],
            &["-I", "@include/flags"],
            &["-I@include/flags"],
            &["-isystem", "-fplugin=x.so"],
            &["-isystem-after", "-I", "-fplugin=x.so"],
            &["-gen-cdb-fragment-path", "x"],
            &["-mmlir", "x"],
            &["-module-dependency-dir", "x"],
            &["-mthread-model", "posix"],
        ] {
            assert!(check(refused).is_err(), "{refused:?}");
        }
    }

    #[test]
    fn unknown_fields_and_os_tables_are_refused() {
        assert!(parse("sourcse = [\"a.c\"]\n")
            .unwrap_err()
            .contains("sourcse"));
        assert!(parse("[win32]\nlink-libs = [\"x\"]\n")
            .unwrap_err()
            .contains("win32"));
    }

    #[test]
    fn link_libs_accept_names_and_library_paths() {
        let native = parse(
            "link-libs = [\"crypto\", \"vendor/libfoo.a\", \"/usr/lib/libsodium.so.23\"]\n\
             [windows]\nlib-dirs = [\"C:/Program Files/OpenSSL/lib\"]\n",
        )
        .unwrap();
        let kinds: Vec<_> = native.link_libs.iter().map(|l| LinkLib::of(l)).collect();
        assert_eq!(
            kinds,
            [
                LinkLib::Name("crypto"),
                LinkLib::Path("vendor/libfoo.a"),
                LinkLib::Path("/usr/lib/libsodium.so.23"),
            ]
        );
    }
}
