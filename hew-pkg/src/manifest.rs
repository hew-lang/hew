//! `hew.toml` manifest parsing for the Hew package manager.

pub use crate::package_name::check_importable;
use std::collections::BTreeMap;
use std::fmt;
use std::path::{Component, Path};

use serde::{Deserialize, Serialize};

mod native;

pub use native::{LinkLib, NativeInputs, NativeLib, NativeOs, RustCrate, SourceLanguage};

// ── Shared manifest schema (single authority in `hew-compile`) ──────────────

pub use hew_compile::{default_edition, DepSpec, DepTable, DEFAULT_EDITION, SUPPORTED_EDITIONS};

/// Entry-point source file assumed when `[package] main` is absent. `hew init`
/// scaffolds this name, so the overwhelming majority of manifests never need
/// the field.
pub const DEFAULT_MAIN: &str = "main.hew";

/// Errors that can occur when reading, parsing, or writing a `hew.toml` manifest.
#[derive(Debug)]
pub enum ManifestError {
    Io(std::io::Error),
    Parse(toml::de::Error),
    Serialize(toml::ser::Error),
    /// The manifest declares an edition this build does not support.
    UnsupportedEdition {
        edition: String,
        supported: &'static [&'static str],
    },
    /// The `[native]` section is malformed.
    InvalidNative(String),
    /// A generation step has invalid or conflicting paths.
    InvalidGenerate(String),
    /// `[package] main` names a file outside the package directory.
    InvalidMain(String),
    /// The manifest is a virtual workspace root, not a package.
    WorkspaceRoot,
    /// The manifest declares both `[package]` and `[workspace]`.
    PackageAndWorkspace,
}

impl fmt::Display for ManifestError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "cannot read manifest: {e}"),
            Self::Parse(e) => write!(f, "invalid manifest: {e}"),
            Self::Serialize(e) => write!(f, "cannot serialize manifest: {e}"),
            Self::UnsupportedEdition {
                edition,
                supported,
            } => write!(
                f,
                "E_UNSUPPORTED_EDITION: hew.toml declares edition = \"{edition}\", which this build does not support (supported: {supported:?})"
            ),
            Self::InvalidNative(msg) => write!(f, "E_INVALID_NATIVE: {msg}"),
            Self::InvalidGenerate(msg) => write!(f, "E_INVALID_GENERATE: {msg}"),
            Self::InvalidMain(main) => write!(
                f,
                "E_INVALID_MAIN: [package] main = \"{main}\" must name a file inside the package, \
                 as a `/`-separated path relative to hew.toml"
            ),
            Self::WorkspaceRoot => f.write_str(
                "this hew.toml is a workspace root, not a package; run in a member or use \
                 `--workspace`",
            ),
            Self::PackageAndWorkspace => f.write_str(
                "E_WORKSPACE_MANIFEST: a hew.toml declares either [package] or [workspace], not \
                 both; a workspace root is a separate manifest that lists its members",
            ),
        }
    }
}

impl std::error::Error for ManifestError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(e) => Some(e),
            Self::Parse(e) => Some(e),
            Self::Serialize(e) => Some(e),
            Self::UnsupportedEdition { .. }
            | Self::InvalidNative(_)
            | Self::InvalidGenerate(_)
            | Self::InvalidMain(_)
            | Self::WorkspaceRoot
            | Self::PackageAndWorkspace => None,
        }
    }
}

impl From<std::io::Error> for ManifestError {
    fn from(e: std::io::Error) -> Self {
        Self::Io(e)
    }
}

impl From<toml::de::Error> for ManifestError {
    fn from(e: toml::de::Error) -> Self {
        Self::Parse(e)
    }
}

impl From<toml::ser::Error> for ManifestError {
    fn from(e: toml::ser::Error) -> Self {
        Self::Serialize(e)
    }
}

/// The `[package]` section of a `hew.toml` manifest.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Package {
    /// Package name (required).
    pub name: String,
    /// Semver version string (required).
    pub version: String,
    /// Optional human-readable description.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    /// Package authors (e.g. `["Alice <alice@example.com>"]`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub authors: Option<Vec<String>>,
    /// SPDX license identifier (e.g. `"MIT"` or `"Apache-2.0"`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub license: Option<String>,
    /// Search keywords for registry discovery (max 5).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keywords: Option<Vec<String>>,
    /// Categories from the fixed taxonomy.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub categories: Option<Vec<String>>,
    /// Project homepage URL.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub homepage: Option<String>,
    /// Source repository URL.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub repository: Option<String>,
    /// Documentation URL.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub documentation: Option<String>,
    /// Path to the README file.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub readme: Option<String>,
    /// Glob patterns to exclude from publishing.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exclude: Option<Vec<String>>,
    /// Glob patterns to include when publishing (overrides exclude).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub include: Option<Vec<String>>,
    /// Hew language edition (e.g. `"2026"`). Defaults to the current edition
    /// when absent from `hew.toml`; a future release will require it explicitly.
    #[serde(default = "default_edition")]
    pub edition: String,
    /// The compiler versions the package supports, as a semver range
    /// (e.g. `">=0.6.1, <0.7.0"`). See [`hew_compile::compiler_supports`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hew: Option<String>,
    /// Entry-point source file, relative to the directory holding `hew.toml`.
    /// Absent means [`DEFAULT_MAIN`]; `hew build`/`hew run`/`hew check` with no
    /// file argument compile this file.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub main: Option<String>,
}

impl Package {
    /// The entry-point source file this package declares, relative to the
    /// directory holding `hew.toml`. Falls back to [`DEFAULT_MAIN`].
    #[must_use]
    pub fn main_source(&self) -> &str {
        self.main.as_deref().unwrap_or(DEFAULT_MAIN)
    }

    /// The entry source of this package at `root`: the declared `main`, else
    /// `main.hew`, else a library's root module, such as `http.hew` for
    /// `acme.http`. Names `main.hew` when neither default exists.
    #[must_use]
    pub fn entry_source(&self, root: &Path) -> String {
        if self.main.is_none() && !root.join(DEFAULT_MAIN).is_file() {
            let library = package_root_source(&self.name);
            if root.join(&library).is_file() {
                return library;
            }
        }
        self.main_source().to_string()
    }

    /// The binary name for this package: the last dotted segment of the
    /// package name, so `hew.db.sqlite` builds `sqlite`.
    #[must_use]
    pub fn binary_name(&self) -> &str {
        self.name.rsplit('.').next().unwrap_or(&self.name)
    }
}

/// Template kind used when generating a default `hew.toml`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ManifestTemplate {
    /// Binary with a `main.hew` entry point.
    Bin,
    /// Library package.
    Lib,
    /// Actor-based project.
    Actor,
}

impl ManifestTemplate {
    #[must_use]
    pub fn description(self) -> &'static str {
        match self {
            Self::Bin => "A Hew binary project",
            Self::Lib => "A Hew library",
            Self::Actor => "A Hew actor project",
        }
    }

    /// Prepare a new package with the publisher's configured defaults.
    #[must_use]
    pub fn manifest(self, name: &str, defaults: Option<&crate::config::Defaults>) -> HewManifest {
        HewManifest {
            package: Package {
                name: name.to_owned(),
                edition: DEFAULT_EDITION.to_owned(),
                version: "0.1.0".into(),
                description: Some(self.description().into()),
                authors: defaults
                    .and_then(|d| d.author.clone())
                    .map(|author| vec![author]),
                license: defaults.and_then(|d| d.license.clone()),
                main: matches!(self, Self::Lib).then(|| self.scaffold_source(name)),
                keywords: None,
                categories: None,
                homepage: None,
                repository: None,
                documentation: None,
                readme: None,
                exclude: None,
                include: None,
                hew: None,
            },
            dependencies: BTreeMap::new(),
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        }
    }

    #[must_use]
    pub fn scaffold_source(self, package_name: &str) -> String {
        match self {
            Self::Bin | Self::Actor => DEFAULT_MAIN.to_string(),
            Self::Lib => package_root_source(package_name),
        }
    }
}

/// Canonical root source for a library package.
///
/// Package names are module paths: `hew.selfqualtype` materializes below
/// `hew/selfqualtype/`, and the final segment names the package's root module,
/// the single file `selfqualtype.hew` beside `hew.toml` (HEW-SPEC-2026
/// §3.5.1). Simple names are the one-segment form of the same rule.
#[must_use]
pub fn package_root_source(package_name: &str) -> String {
    let leaf = package_name.rsplit('.').next().unwrap_or(package_name);
    format!("{leaf}.hew")
}

/// A parsed `hew.toml` manifest.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct HewManifest {
    /// `[package]` metadata.
    pub package: Package,
    /// `[dependencies]` map from module path to dependency specification.
    #[serde(default)]
    pub dependencies: BTreeMap<String, DepSpec>,
    /// `[dev-dependencies]` — not pulled transitively.
    #[serde(
        default,
        rename = "dev-dependencies",
        skip_serializing_if = "BTreeMap::is_empty"
    )]
    pub dev_dependencies: BTreeMap<String, DepSpec>,
    /// `[features]` — named feature flags and their implications.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub features: BTreeMap<String, Vec<String>>,
    /// `[native]` — optional native code backing this package's externs.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub native: Option<NativeLib>,
    /// Ordered build-time source generation steps.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub generate: Vec<crate::generate::GenerateStep>,
}

impl HewManifest {
    /// Returns a one-line human-readable summary of this manifest.
    #[must_use]
    pub fn summary(&self) -> String {
        use std::fmt::Write as _;
        let mut s = format!("{} v{}", self.package.name, self.package.version);
        if let Some(desc) = &self.package.description {
            let _ = write!(s, ": {desc}");
        }
        if let Some(authors) = &self.package.authors {
            if !authors.is_empty() {
                let _ = write!(s, " by {}", authors.join(", "));
            }
        }
        if let Some(license) = &self.package.license {
            let _ = write!(s, " [{license}]");
        }
        if !self.dependencies.is_empty() {
            let n = self.dependencies.len();
            let _ = write!(s, " ({n} dep{})", if n == 1 { "" } else { "s" });
        }
        s
    }
}

/// Parse a `hew.toml` manifest at `path`.
///
/// # Errors
///
/// Returns [`ManifestError`] when the file cannot be read or its TOML is
/// malformed / missing required fields.
pub fn parse_manifest(path: &Path) -> Result<HewManifest, ManifestError> {
    parse_manifest_text(&std::fs::read_to_string(path)?)
}

/// Parse the `hew.toml` at `path` only when it declares `[native]`.
///
/// A program that compiles a module reads the nearest `hew.toml` for its
/// native code and nothing else, so a manifest without `[native]` (a
/// workspace root, a dependency list, a bare `[package]`) is not required to
/// be a complete package manifest.
///
/// # Errors
///
/// Returns [`ManifestError`] when the file cannot be read or is not TOML, or
/// when it declares `[native]` and is not a valid package manifest.
pub fn parse_native_manifest(path: &Path) -> Result<Option<HewManifest>, ManifestError> {
    let text = std::fs::read_to_string(path)?;
    let table: toml::Table = toml::from_str(&text)?;
    if table.contains_key("native") {
        parse_manifest_text(&text).map(Some)
    } else {
        Ok(None)
    }
}

/// The `[native]` section alone, ignoring the rest of the manifest.
#[derive(Deserialize)]
struct NativeProbe {
    #[serde(rename = "native")]
    _native: Option<NativeLib>,
}

/// The `[native]` fields that Cargo.toml now owns, with their positions, so
/// an old manifest is refused with the line to delete.
#[derive(Deserialize)]
struct RemovedNativeProbe {
    native: Option<RemovedNativeFields>,
}

#[derive(Deserialize)]
struct RemovedNativeFields {
    lib: Option<toml::Spanned<toml::Value>>,
    kind: Option<toml::Spanned<toml::Value>>,
}

/// Refuse `[native] lib` and `kind`, naming the first one's line.
fn refuse_removed_native_fields(text: &str) -> Result<(), ManifestError> {
    let Ok(RemovedNativeProbe {
        native: Some(native),
    }) = toml::from_str::<RemovedNativeProbe>(text)
    else {
        return Ok(());
    };
    let first = [("lib", native.lib), ("kind", native.kind)]
        .into_iter()
        .filter_map(|(field, value)| value.map(|value| (value.span().start, field)))
        .min();
    match first {
        Some((offset, field)) => {
            let line = text[..offset].matches('\n').count() + 1;
            Err(ManifestError::InvalidNative(format!(
                "line {line}: [native] `{field}` is no longer read: `lib`/`kind` are read from \
                 Cargo.toml; remove them"
            )))
        }
        None => Ok(()),
    }
}

/// Parse manifest text with every check [`parse_manifest`] applies.
///
/// # Errors
///
/// Returns [`ManifestError`] when the text is not a valid package manifest.
pub(crate) fn parse_manifest_text(text: &str) -> Result<HewManifest, ManifestError> {
    // Read `[native]` on its own first, so every way it can be malformed
    // (a wrong type, an unknown field, an unknown OS table) carries
    // `E_INVALID_NATIVE`, with the source line, instead of a bare serde
    // message. Malformed TOML stays a plain parse error.
    let table: toml::Table = toml::from_str(text)?;
    if crate::workspace::declares_workspace(&table) {
        return Err(if table.contains_key("package") {
            ManifestError::PackageAndWorkspace
        } else {
            ManifestError::WorkspaceRoot
        });
    }
    if table.contains_key("native") {
        refuse_removed_native_fields(text)?;
        toml::from_str::<NativeProbe>(text)
            .map_err(|e| ManifestError::InvalidNative(e.to_string()))?;
    }
    let manifest: HewManifest = toml::from_str(text)?;
    if !SUPPORTED_EDITIONS.contains(&manifest.package.edition.as_str()) {
        return Err(ManifestError::UnsupportedEdition {
            edition: manifest.package.edition.clone(),
            supported: SUPPORTED_EDITIONS,
        });
    }
    if let Some(native) = &manifest.native {
        native.validate().map_err(ManifestError::InvalidNative)?;
    }
    crate::generate::step_order(&manifest.generate).map_err(ManifestError::InvalidGenerate)?;
    if let Some(main) = &manifest.package.main {
        if !is_package_file(main) {
            return Err(ManifestError::InvalidMain(main.clone()));
        }
    }
    Ok(manifest)
}

/// Whether `path` names a file below the package directory: `/`-separated
/// plain segments, with no root, drive, parent step or backslash on any host.
fn is_package_file(path: &str) -> bool {
    !path.contains(['\\', ':'])
        && Path::new(path)
            .components()
            .all(|component| matches!(component, Component::Normal(_) | Component::CurDir))
        && Path::new(path)
            .components()
            .any(|component| matches!(component, Component::Normal(_)))
}

/// Write a default `hew.toml` for a new project named `name` to `path`.
///
/// # Errors
///
/// Returns [`ManifestError`] when the file cannot be written.
#[cfg(test)]
pub fn write_default_manifest(path: &Path, name: &str) -> Result<(), ManifestError> {
    write_manifest_with_template(path, name, ManifestTemplate::Bin)
}

/// Write a `hew.toml` for a new project named `name` using the given template.
///
/// # Errors
///
/// Returns [`ManifestError`] when the file cannot be written.
pub fn write_manifest_with_template(
    path: &Path,
    name: &str,
    template: ManifestTemplate,
) -> Result<(), ManifestError> {
    save_manifest(path, &template.manifest(name, None))
}

/// Serialize `manifest` and write it to `path`, overwriting any existing file.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be serialized or the file
/// cannot be written.
pub fn save_manifest(path: &Path, manifest: &HewManifest) -> Result<(), ManifestError> {
    let content = toml::to_string(manifest)?;
    std::fs::write(path, content)?;
    Ok(())
}

/// Add or update a dependency in the `hew.toml` at `path`.
///
/// Reads the existing manifest, inserts `name = version` into `[dependencies]`,
/// then writes the manifest back.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be read, parsed,
/// serialized, or written.
pub fn add_dependency(
    path: &Path,
    name: &str,
    version: &str,
    registry: Option<&str>,
) -> Result<(), ManifestError> {
    let mut manifest = parse_manifest(path)?;
    let dep_spec = match registry {
        Some(registry) => DepSpec::Table(DepTable {
            version: version.to_string(),
            optional: None,
            features: None,
            default_features: None,
            registry: Some(registry.to_string()),
            path: None,
        }),
        None => DepSpec::Version(version.to_string()),
    };
    manifest.dependencies.insert(name.to_string(), dep_spec);
    save_manifest(path, &manifest)
}

/// Add or update a local path dependency in the `hew.toml` at `path`.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be read, parsed,
/// serialized, or written.
pub fn add_path_dependency(
    path: &Path,
    name: &str,
    version: &str,
    dependency_path: &Path,
) -> Result<(), ManifestError> {
    let mut manifest = parse_manifest(path)?;
    manifest.dependencies.insert(
        name.to_string(),
        DepSpec::Table(DepTable {
            version: version.to_string(),
            optional: None,
            features: None,
            default_features: None,
            registry: None,
            // A manifest is shared between platforms, and all of them read `/`.
            path: Some(
                dependency_path
                    .to_string_lossy()
                    .replace(std::path::MAIN_SEPARATOR, "/"),
            ),
        }),
    );
    save_manifest(path, &manifest)
}

/// Check a package's `[package] hew` range against the running compiler.
/// A package without a range supports every compiler.
///
/// # Errors
///
/// Returns an `E_PKG_COMPILER_RANGE` diagnostic when the range does not
/// parse or excludes the running compiler.
pub fn check_compiler_range(package: &Package) -> Result<(), String> {
    let Some(range) = package.hew.as_deref() else {
        return Ok(());
    };
    match hew_compile::compiler_supports(range) {
        Ok(true) => Ok(()),
        Ok(false) => Err(format!(
            "E_PKG_COMPILER_RANGE: {} requires hew `{range}`, but this compiler is {}",
            package.name,
            hew_compile::COMPILER_VERSION
        )),
        Err(error) => Err(format!(
            "E_PKG_COMPILER_RANGE: `[package] hew = \"{range}\"` is not a semver range: {error}"
        )),
    }
}

/// Validate that a manifest has all required fields for publishing.
///
/// Returns a list of missing field names. An empty list means the manifest is
/// ready to publish.
#[must_use]
pub fn validate_for_publish(manifest: &HewManifest) -> Vec<&'static str> {
    let mut missing = Vec::new();
    if manifest.package.name.is_empty() {
        missing.push("name");
    }
    if manifest.package.version.is_empty() {
        missing.push("version");
    }
    if manifest
        .package
        .description
        .as_ref()
        .is_none_or(String::is_empty)
    {
        missing.push("description");
    }
    if manifest
        .package
        .license
        .as_ref()
        .is_none_or(String::is_empty)
    {
        missing.push("license");
    }
    if manifest.package.authors.as_ref().is_none_or(Vec::is_empty) {
        missing.push("authors");
    }
    // Path dependencies are not publishable.
    for (name, spec) in &manifest.dependencies {
        if matches!(spec, DepSpec::Table(t) if t.path.is_some()) {
            missing.push("dependencies: path deps not publishable");
            let _ = name; // used for error context in future
            break;
        }
    }
    missing
}

/// Remove a dependency from the `hew.toml` at `path`.
///
/// Returns `true` if the dependency was present and removed, `false` if it
/// was not found.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be read, parsed,
/// serialized, or written.
pub fn remove_dependency(path: &Path, name: &str) -> Result<bool, ManifestError> {
    let mut manifest = parse_manifest(path)?;
    let removed = manifest.dependencies.remove(name).is_some();
    if removed {
        save_manifest(path, &manifest)?;
    }
    Ok(removed)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write as _;

    fn write_temp(content: &str) -> tempfile::NamedTempFile {
        let mut f = tempfile::NamedTempFile::new().unwrap();
        f.write_all(content.as_bytes()).unwrap();
        f
    }

    #[test]
    fn main_must_name_a_file_inside_the_package() {
        let manifest = |main: &str| {
            parse_manifest_text(&format!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\nmain = {main:?}\n"
            ))
        };
        for inside in ["app.hew", "./src/app.hew", "src/bin/app.hew"] {
            assert_eq!(manifest(inside).unwrap().package.main_source(), inside);
        }
        for outside in [
            "../outside/app.hew",
            "src/../../app.hew",
            "/etc/hostname",
            "C:/app.hew",
            "src\\app.hew",
            "",
            ".",
        ] {
            assert!(
                matches!(manifest(outside), Err(ManifestError::InvalidMain(ref main)) if main == outside),
                "{outside:?} was accepted"
            );
        }
    }

    #[test]
    fn parse_minimal_manifest() {
        let f = write_temp("[package]\nname = \"myproject\"\nversion = \"0.1.0\"\n");
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.name, "myproject");
        assert_eq!(m.package.version, "0.1.0");
        assert!(m.package.description.is_none());
        assert!(m.dependencies.is_empty());
    }

    #[test]
    fn parse_full_manifest() {
        let f = write_temp(
            "[package]\nname = \"myproject\"\nversion = \"0.1.0\"\ndescription = \"An example Hew project\"\n\n[dependencies]\n\"std::net::http\" = \"1.0\"\n\"ecosystem::db::postgres\" = \"1.0\"\n\"myorg::router\" = \"0.5\"\n",
        );
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.name, "myproject");
        assert_eq!(
            m.package.description.as_deref(),
            Some("An example Hew project")
        );
        assert_eq!(m.dependencies["std::net::http"].version_req(), "1.0");
        assert_eq!(
            m.dependencies["ecosystem::db::postgres"].version_req(),
            "1.0"
        );
        assert_eq!(m.dependencies["myorg::router"].version_req(), "0.5");
    }

    #[test]
    fn parse_native_section_with_a_crate() {
        let f = write_temp(
            "[package]\nname = \"hew::db::sqlite\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n[native]\ncrate = \".\"\nlink-libs = [\"sqlite3\"]\n",
        );
        let m = parse_manifest(f.path()).unwrap();
        let n = m.native.expect("native section");
        assert_eq!(n.rust_crate().expect("rust crate").dir, ".");
        assert_eq!(n.inputs_for(NativeOs::Linux).link_libs, ["sqlite3"]);
    }

    #[test]
    fn native_lib_and_kind_are_refused_with_their_line() {
        for (fields, line, field) in [
            ("crate = \".\"\nlib = \"x\"\n", 8, "lib"),
            ("kind = \"staticlib\"\ncrate = \".\"\n", 7, "kind"),
            ("crate = \".\"\nkind = \"cdylib\"\nlib = \"x\"\n", 8, "kind"),
        ] {
            let f = write_temp(&format!(
                "[package]\nname = \"p\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n[native]\n{fields}"
            ));
            let error = parse_manifest(f.path()).unwrap_err().to_string();
            assert!(
                error.starts_with(&format!(
                    "E_INVALID_NATIVE: line {line}: [native] `{field}` is no longer read"
                )),
                "{fields}: {error}"
            );
            assert!(
                error.contains("read from Cargo.toml; remove them"),
                "{error}"
            );
        }
    }

    #[test]
    fn native_roundtrips_through_serialize() {
        let f = write_temp(
            "[package]\nname = \"p\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n[native]\ncrate = \"native\"\n",
        );
        let m = parse_manifest(f.path()).unwrap();
        let serialized = toml::to_string(&m).unwrap();
        assert!(serialized.contains("[native]"), "{serialized}");
        assert!(serialized.contains("crate = \"native\""), "{serialized}");
    }

    #[test]
    fn missing_required_field_is_error() {
        let f = write_temp("[package]\nname = \"missingversion\"\n");
        assert!(parse_manifest(f.path()).is_err());
    }

    #[test]
    fn missing_file_is_error() {
        let path = std::path::Path::new("/tmp/nonexistent_hew_manifest_xyz_pkg.toml");
        assert!(parse_manifest(path).is_err());
    }

    #[test]
    fn write_and_read_default_manifest() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_default_manifest(&path, "testproject").unwrap();
        let m = parse_manifest(&path).unwrap();
        assert_eq!(m.package.name, "testproject");
        assert_eq!(m.package.version, "0.1.0");
        assert!(m.dependencies.is_empty());
    }

    #[test]
    fn add_dependency_to_manifest() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_default_manifest(&path, "myproject").unwrap();
        add_dependency(&path, "ecosystem::db::postgres", "1.0", None).unwrap();
        let m = parse_manifest(&path).unwrap();
        assert_eq!(
            m.dependencies["ecosystem::db::postgres"].version_req(),
            "1.0"
        );
    }

    #[test]
    fn add_dependency_updates_existing() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_default_manifest(&path, "myproject").unwrap();
        add_dependency(&path, "std::net::http", "1.0", None).unwrap();
        add_dependency(&path, "std::net::http", "2.0", None).unwrap();
        let m = parse_manifest(&path).unwrap();
        assert_eq!(m.dependencies["std::net::http"].version_req(), "2.0");
        assert_eq!(m.dependencies.len(), 1);
    }

    #[test]
    fn add_dependency_persists_named_registry() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_default_manifest(&path, "myproject").unwrap();
        add_dependency(&path, "corp::auth", "1.0", Some("internal")).unwrap();

        let manifest = parse_manifest(&path).unwrap();
        match &manifest.dependencies["corp::auth"] {
            DepSpec::Table(table) => {
                assert_eq!(table.version, "1.0");
                assert_eq!(table.registry.as_deref(), Some("internal"));
            }
            DepSpec::Version(_) => panic!("expected table dependency"),
        }
    }

    #[test]
    fn path_dependency_defaults_to_any_version() {
        let file = write_temp(concat!(
            "[package]\n",
            "name = \"app\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "local = { path = \"../local\" }\n",
        ));

        let manifest = parse_manifest(file.path()).unwrap();
        let DepSpec::Table(dependency) = &manifest.dependencies["local"] else {
            panic!("expected path dependency table");
        };
        assert_eq!(dependency.version, "*");
        assert_eq!(dependency.path.as_deref(), Some("../local"));
    }

    #[test]
    fn add_path_dependency_persists_local_source() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_default_manifest(&path, "myproject").unwrap();

        add_path_dependency(&path, "local", "*", Path::new("../local")).unwrap();

        let manifest = parse_manifest(&path).unwrap();
        let DepSpec::Table(dependency) = &manifest.dependencies["local"] else {
            panic!("expected path dependency table");
        };
        assert_eq!(dependency.version, "*");
        assert_eq!(dependency.path.as_deref(), Some("../local"));
        assert!(dependency.registry.is_none());
    }

    #[test]
    fn parse_manifest_with_all_new_fields() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"fullpkg\"\n",
            "version = \"1.2.3\"\n",
            "description = \"Full metadata\"\n",
            "authors = [\"Alice <alice@example.com>\", \"Bob\"]\n",
            "license = \"MIT\"\n",
            "keywords = [\"actor\", \"concurrency\"]\n",
            "homepage = \"https://example.com\"\n",
            "repository = \"https://github.com/example/fullpkg\"\n",
            "readme = \"README.md\"\n",
            "exclude = [\"tests/*\", \".github/*\"]\n",
            "\n[dependencies]\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.name, "fullpkg");
        assert_eq!(m.package.version, "1.2.3");
        assert_eq!(
            m.package.authors.as_deref().unwrap(),
            &["Alice <alice@example.com>", "Bob"]
        );
        assert_eq!(m.package.license.as_deref(), Some("MIT"));
        assert_eq!(
            m.package.keywords.as_deref().unwrap(),
            &["actor", "concurrency"]
        );
        assert_eq!(m.package.homepage.as_deref(), Some("https://example.com"));
        assert_eq!(
            m.package.repository.as_deref(),
            Some("https://github.com/example/fullpkg")
        );
        assert_eq!(m.package.readme.as_deref(), Some("README.md"));
        assert_eq!(
            m.package.exclude.as_deref().unwrap(),
            &["tests/*", ".github/*"]
        );
    }

    #[test]
    fn old_format_backward_compat() {
        let f = write_temp("[package]\nname = \"oldpkg\"\nversion = \"0.1.0\"\n");
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.name, "oldpkg");
        assert!(m.package.description.is_none());
        assert!(m.package.authors.is_none());
        assert!(m.package.license.is_none());
        assert!(m.package.keywords.is_none());
        assert!(m.package.homepage.is_none());
        assert!(m.package.repository.is_none());
        assert!(m.package.readme.is_none());
        assert!(m.package.exclude.is_none());
    }

    #[test]
    fn roundtrip_with_new_fields() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        let manifest = HewManifest {
            package: Package {
                name: "roundtrip".to_string(),
                version: "0.2.0".to_string(),
                description: Some("Roundtrip test".to_string()),
                authors: Some(vec!["Carol".to_string()]),
                license: Some("Apache-2.0".to_string()),
                keywords: Some(vec!["test".to_string()]),
                categories: None,
                homepage: None,
                repository: Some("https://github.com/example/roundtrip".to_string()),
                documentation: None,
                readme: None,
                exclude: Some(vec!["target/*".to_string()]),
                include: None,
                edition: default_edition(),
                hew: None,
                main: None,
            },
            dependencies: BTreeMap::new(),
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };
        save_manifest(&path, &manifest).unwrap();
        let m = parse_manifest(&path).unwrap();
        assert_eq!(m.package.name, "roundtrip");
        assert_eq!(m.package.license.as_deref(), Some("Apache-2.0"));
        assert_eq!(m.package.authors.as_deref().unwrap(), &["Carol"]);
        assert!(m.package.homepage.is_none());
        assert!(m.package.readme.is_none());
        assert_eq!(
            m.package.repository.as_deref(),
            Some("https://github.com/example/roundtrip")
        );
        assert_eq!(m.package.exclude.as_deref().unwrap(), &["target/*"]);
    }

    #[test]
    fn manifest_template_descriptions() {
        let dir = tempfile::tempdir().unwrap();
        for (template, expected_desc, expected_source) in [
            (ManifestTemplate::Bin, "A Hew binary project", "main.hew"),
            (ManifestTemplate::Lib, "A Hew library", "tpl.hew"),
            (ManifestTemplate::Actor, "A Hew actor project", "main.hew"),
        ] {
            let path = dir.path().join(format!("{template:?}.toml"));
            write_manifest_with_template(&path, "tpl", template).unwrap();
            let m = parse_manifest(&path).unwrap();
            assert_eq!(m.package.description.as_deref(), Some(expected_desc));
            assert_eq!(m.package.name, "tpl");
            assert_eq!(m.package.version, "0.1.0");
            assert_eq!(template.description(), expected_desc);
            assert_eq!(template.scaffold_source("tpl"), expected_source);
        }
    }

    #[test]
    fn dotted_library_root_uses_final_package_segment() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        write_manifest_with_template(&path, "hew.selfqualtype", ManifestTemplate::Lib).unwrap();

        let manifest = parse_manifest(&path).unwrap();
        assert_eq!(package_root_source("local_dep"), "local_dep.hew");
        assert_eq!(package_root_source("hew.selfqualtype"), "selfqualtype.hew");
        assert_eq!(manifest.package.main_source(), "selfqualtype.hew");
    }

    #[test]
    fn summary_includes_authors_and_license() {
        let m = HewManifest {
            package: Package {
                name: "sumtest".to_string(),
                version: "1.0.0".to_string(),
                description: Some("A test".to_string()),
                authors: Some(vec!["Alice".to_string(), "Bob".to_string()]),
                license: Some("MIT".to_string()),
                keywords: None,
                categories: None,
                homepage: None,
                repository: None,
                documentation: None,
                readme: None,
                exclude: None,
                include: None,
                edition: default_edition(),
                hew: None,
                main: None,
            },
            dependencies: BTreeMap::new(),
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };
        let s = m.summary();
        assert!(s.contains("by Alice, Bob"), "summary = {s}");
        assert!(s.contains("[MIT]"), "summary = {s}");
    }

    #[test]
    fn parse_table_dependency() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"tabdep\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "\"std::net::http\" = \"^1.0\"\n",
            "\"alice::db::postgres\" = { version = \"^2.0\", optional = true }\n",
            "\"alice::telemetry\" = { version = \"^1.0\", features = [\"otlp\"] }\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.dependencies["std::net::http"].version_req(), "^1.0");
        assert!(matches!(
            m.dependencies["std::net::http"],
            DepSpec::Version(_)
        ));

        assert_eq!(m.dependencies["alice::db::postgres"].version_req(), "^2.0");
        match &m.dependencies["alice::db::postgres"] {
            DepSpec::Table(t) => assert_eq!(t.optional, Some(true)),
            DepSpec::Version(_) => panic!("expected table dep"),
        }

        assert_eq!(m.dependencies["alice::telemetry"].version_req(), "^1.0");
        match &m.dependencies["alice::telemetry"] {
            DepSpec::Table(t) => {
                assert_eq!(t.features.as_deref().unwrap(), &["otlp"]);
            }
            DepSpec::Version(_) => panic!("expected table dep"),
        }
    }

    #[test]
    fn parse_dev_dependencies() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"devdep\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "\"std::net::http\" = \"^1.0\"\n",
            "\n[dev-dependencies]\n",
            "\"testing::assert\" = \"^1.0\"\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.dependencies.len(), 1);
        assert_eq!(m.dev_dependencies.len(), 1);
        assert_eq!(m.dev_dependencies["testing::assert"].version_req(), "^1.0");
    }

    /// The unquoted dotted key `hew.math.stats = "0.3"` under
    /// `[dev-dependencies]` parses as a nested TOML table
    /// (`dev-dependencies.hew = { math = { stats = "0.3" } }`), which
    /// silently produced a default-valued `DepTable` for `hew` before
    /// `deny_unknown_fields` — the unrecognized `math` field was dropped
    /// rather than rejected. `DepTable`'s `deny_unknown_fields` is what
    /// catches this, since `dev_dependencies`'s own key (`hew`) is an
    /// arbitrary map key, not a struct field.
    #[test]
    fn dev_dependencies_typo_rejected_by_dep_table() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"typo\"\n",
            "version = \"0.1.0\"\n",
            "\n[dev-dependencies]\n",
            "hew.math.stats = \"0.3\"\n",
        ));
        let error = parse_manifest(f.path()).expect_err("unknown field must be rejected");
        let message = error.to_string();
        assert!(
            message.contains("math"),
            "error should name the unrecognized field: {message}"
        );
    }

    #[test]
    fn hew_manifest_rejects_unknown_top_level_field() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"unknownfield\"\n",
            "version = \"0.1.0\"\n",
            "\nunknown-section-value = true\n",
        ));
        let error = parse_manifest(f.path()).expect_err("unknown top-level field must be rejected");
        assert!(
            error.to_string().contains("unknown-section-value"),
            "{error}"
        );
    }

    #[test]
    fn package_rejects_unknown_field() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"unknownpkgfield\"\n",
            "version = \"0.1.0\"\n",
            "typo-field = \"oops\"\n",
        ));
        let error = parse_manifest(f.path()).expect_err("unknown package field must be rejected");
        assert!(error.to_string().contains("typo-field"), "{error}");
    }

    #[test]
    fn native_lib_rejects_unknown_field() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"unknownnativefield\"\n",
            "version = \"0.1.0\"\n",
            "edition = \"2026\"\n",
            "\n[native]\n",
            "crate = \".\"\n",
            "typo = \"oops\"\n",
        ));
        let error = parse_manifest(f.path()).expect_err("unknown native field must be rejected");
        assert!(error.to_string().contains("typo"), "{error}");
    }

    /// The cargo-conventional `default-features` spelling is the accepted
    /// one (`DepTable::default_features` is `#[serde(rename =
    /// "default-features")]`); the underscore spelling is now unknown.
    #[test]
    fn dep_table_accepts_hyphenated_default_features() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"defaultfeatures\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "pkg = { version = \"^1.0\", default-features = false }\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        let DepSpec::Table(dep) = &m.dependencies["pkg"] else {
            panic!("expected table dependency");
        };
        assert_eq!(dep.default_features, Some(false));
    }

    #[test]
    fn parse_features() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"feat\"\n",
            "version = \"0.1.0\"\n",
            "\n[features]\n",
            "default = [\"json\"]\n",
            "json = []\n",
            "tls = [\"std::crypto\"]\n",
            "full = [\"json\", \"tls\"]\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.features["default"], vec!["json"]);
        assert!(m.features["json"].is_empty());
        assert_eq!(m.features["tls"], vec!["std::crypto"]);
        assert_eq!(m.features["full"], vec!["json", "tls"]);
    }

    #[test]
    fn parse_edition_and_hew_version() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"edpkg\"\n",
            "version = \"0.1.0\"\n",
            "edition = \"2026\"\n",
            "hew = \">=0.8.0\"\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.edition, "2026");
        assert_eq!(m.package.hew.as_deref(), Some(">=0.8.0"));
    }

    #[test]
    fn missing_edition_defaults_to_current() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"defpkg\"\n",
            "version = \"0.1.0\"\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        assert_eq!(m.package.edition, "2026");
    }

    #[test]
    fn unsupported_edition_is_rejected() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"futurepkg\"\n",
            "version = \"0.1.0\"\n",
            "edition = \"2027\"\n",
        ));
        let err = parse_manifest(f.path()).expect_err("edition 2027 must be rejected");
        match err {
            ManifestError::UnsupportedEdition { edition, supported } => {
                assert_eq!(edition, "2027");
                assert_eq!(supported, SUPPORTED_EDITIONS);
            }
            other => panic!("expected UnsupportedEdition, got {other:?}"),
        }
    }

    #[test]
    fn parse_path_dependency() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"pathdep\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "\"alice::router\" = { version = \"^1.0\", path = \"../router\" }\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        match &m.dependencies["alice::router"] {
            DepSpec::Table(t) => {
                assert_eq!(t.path.as_deref(), Some("../router"));
            }
            DepSpec::Version(_) => panic!("expected table dep"),
        }
    }

    #[test]
    fn parse_registry_override_dependency() {
        let f = write_temp(concat!(
            "[package]\n",
            "name = \"regdep\"\n",
            "version = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "\"corp::auth\" = { version = \"^1.0\", registry = \"internal\" }\n",
        ));
        let m = parse_manifest(f.path()).unwrap();
        match &m.dependencies["corp::auth"] {
            DepSpec::Table(t) => {
                assert_eq!(t.registry.as_deref(), Some("internal"));
            }
            DepSpec::Version(_) => panic!("expected table dep"),
        }
    }

    #[test]
    fn validate_publish_complete() {
        let m = HewManifest {
            package: Package {
                name: "valid".to_string(),
                version: "1.0.0".to_string(),
                description: Some("A package".to_string()),
                authors: Some(vec!["Alice".to_string()]),
                license: Some("MIT".to_string()),
                keywords: None,
                categories: None,
                homepage: None,
                repository: None,
                documentation: None,
                readme: None,
                exclude: None,
                include: None,
                edition: default_edition(),
                hew: None,
                main: None,
            },
            dependencies: BTreeMap::new(),
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };
        assert!(validate_for_publish(&m).is_empty());
    }

    #[test]
    fn validate_publish_missing_fields() {
        let m = HewManifest {
            package: Package {
                name: "incomplete".to_string(),
                version: "1.0.0".to_string(),
                description: None,
                authors: None,
                license: None,
                keywords: None,
                categories: None,
                homepage: None,
                repository: None,
                documentation: None,
                readme: None,
                exclude: None,
                include: None,
                edition: default_edition(),
                hew: None,
                main: None,
            },
            dependencies: BTreeMap::new(),
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };
        let missing = validate_for_publish(&m);
        assert!(missing.contains(&"description"));
        assert!(missing.contains(&"license"));
        assert!(missing.contains(&"authors"));
    }

    #[test]
    fn validate_publish_rejects_path_deps() {
        let mut deps = BTreeMap::new();
        deps.insert(
            "local::dep".to_string(),
            DepSpec::Table(DepTable {
                version: "^1.0".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: None,
                path: Some("../local".to_string()),
            }),
        );
        let m = HewManifest {
            package: Package {
                name: "pathdep".to_string(),
                version: "1.0.0".to_string(),
                description: Some("Has path dep".to_string()),
                authors: Some(vec!["Alice".to_string()]),
                license: Some("MIT".to_string()),
                keywords: None,
                categories: None,
                homepage: None,
                repository: None,
                documentation: None,
                readme: None,
                exclude: None,
                include: None,
                edition: default_edition(),
                hew: None,
                main: None,
            },
            dependencies: deps,
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };
        let missing = validate_for_publish(&m);
        assert!(!missing.is_empty());
    }

    fn pkg_validate_manifest_text(text: &str) -> Result<(), String> {
        let manifest = parse_manifest_text(text).map_err(|e| e.to_string())?;
        check_compiler_range(&manifest.package)
    }

    const SHARED_ACCEPTED_MANIFESTS: &[(&str, &str)] = &[
        (
            "minimal_default_edition",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
        ),
        (
            "explicit_supported_edition",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
        ),
        (
            "shorthand_dep_spec",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "\"std::net::http\" = \"^1.0\"\n",
            ),
        ),
        (
            "table_dep_with_default_features_false",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "pkg = { version = \"^1.0\", default-features = false }\n",
            ),
        ),
        (
            "table_dep_with_all_fields_and_path_dep",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "full = { version = \"^2.0\", optional = true, features = [\"tls\"], default-features = false, registry = \"internal\" }\n",
                "local = { path = \"../local\" }\n",
            ),
        ),
        (
            "dev_dependencies_shorthand_and_table",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dev-dependencies]\n",
                "\"testing::assert\" = \"^1.0\"\n",
                "helper = { version = \"^0.2\", default-features = false, features = [\"mock\"] }\n",
            ),
        ),
        (
            "compatible_compiler_range",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "hew = \">=0.1.0\"\n",
            ),
        ),
    ];

    const SHARED_REJECTED_MANIFESTS: &[(&str, &str, &str)] = &[
        (
            "underscore_default_features_in_deps",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "pkg = { version = \"^1.0\", default_features = false }\n",
            ),
            "default_features",
        ),
        (
            "underscore_default_features_in_dev_deps",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dev-dependencies]\n",
                "pkg = { version = \"^1.0\", default_features = false }\n",
            ),
            "default_features",
        ),
        (
            "unknown_field_in_dep_table",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "pkg = { version = \"^1.0\", bogus = true }\n",
            ),
            "bogus",
        ),
        (
            "unquoted_dotted_key_in_deps",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "hew.math.stats = \"0.3\"\n",
            ),
            "math",
        ),
        (
            "unquoted_dotted_key_in_dev_deps",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dev-dependencies]\n",
                "hew.math.stats = \"0.3\"\n",
            ),
            "math",
        ),
        (
            "non_string_non_table_dep_spec",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "pkg = 123\n",
            ),
            "",
        ),
        (
            "unsupported_edition",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "edition = \"2027\"\n",
            ),
            "E_UNSUPPORTED_EDITION",
        ),
        (
            "empty_edition",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "edition = \"\"\n",
            ),
            "E_UNSUPPORTED_EDITION",
        ),
        (
            "incompatible_compiler_range",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "hew = \">=99.0.0\"\n",
            ),
            ">=99.0.0",
        ),
        (
            "invalid_compiler_range_syntax",
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "hew = \"not-a-semver\"\n",
            ),
            "",
        ),
        ("malformed_toml", "this is not valid toml {{{\n", ""),
    ];

    #[test]
    fn shared_manifest_corpus_parity_between_hew_compile_and_hew_pkg() {
        assert_eq!(SUPPORTED_EDITIONS, hew_compile::SUPPORTED_EDITIONS);
        assert_eq!(DEFAULT_EDITION, hew_compile::DEFAULT_EDITION);
        assert_eq!(default_edition(), hew_compile::default_edition());

        for (label, text) in SHARED_ACCEPTED_MANIFESTS {
            let pkg_res = pkg_validate_manifest_text(text);
            let compile_res = hew_compile::validate_manifest_text(text);
            assert!(
                pkg_res.is_ok(),
                "{label}: hew-pkg unexpectedly rejected valid manifest: {pkg_res:?}"
            );
            assert!(
                compile_res.is_ok(),
                "{label}: hew-compile unexpectedly rejected valid manifest: {compile_res:?}"
            );
        }

        for (label, text, expected_fragment) in SHARED_REJECTED_MANIFESTS {
            let pkg_err = pkg_validate_manifest_text(text)
                .expect_err(&format!("{label}: hew-pkg must reject invalid manifest"));
            let compile_err = hew_compile::validate_manifest_text(text).expect_err(&format!(
                "{label}: hew-compile must reject invalid manifest"
            ));
            if !expected_fragment.is_empty() {
                assert!(
                    pkg_err.contains(expected_fragment),
                    "{label}: hew-pkg error missing `{expected_fragment}`: {pkg_err}"
                );
                assert!(
                    compile_err.message.contains(expected_fragment),
                    "{label}: hew-compile error missing `{expected_fragment}`: {}",
                    compile_err.message
                );
            }
        }
    }
}
