//! Project manifest, lockfile, edition, and compiler-version loading.

use std::collections::BTreeMap;
use std::fmt;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use serde::{de::DeserializeOwned, Deserialize, Serialize};

use crate::diagnostics::FrontendFailure;
use crate::frontend_options::FrontendOptions;
use crate::source_set::{read_source, SourceSet, EMPTY_DOCUMENTS};

#[derive(Debug)]
pub(crate) struct LockedPackageCheck {
    pub(crate) package_dir: PathBuf,
    pub(crate) name: String,
    pub(crate) version: String,
}

pub(crate) struct ProjectContext {
    pub(crate) source: Arc<str>,
    pub(crate) project_dir: PathBuf,
    pub(crate) manifest_deps: Option<Vec<String>>,
    pub(crate) package_name: Option<String>,
    pub(crate) locked_versions: Option<Vec<(String, String)>>,
}

pub(crate) fn load_project_context(
    input: &str,
    options: Option<&FrontendOptions>,
    source_override: Option<&str>,
) -> Result<ProjectContext, FrontendFailure> {
    // A directory is a package root, not a source file. The CLI resolves
    // package forms through the manifest before calling in here; anything else
    // reaching this point gets a real diagnostic rather than the raw
    // `Is a directory` OS error a bare read would surface.
    let documents = options.map_or(&*EMPTY_DOCUMENTS, |options| &options.documents);
    let source = if let Some(source) = source_override {
        documents
            .get(Path::new(input))
            .map_or_else(|| Arc::from(source), Arc::from)
    } else {
        if documents.filesystem && Path::new(input).is_dir() {
            return Err(FrontendFailure::message_only(format!(
                "Error: {input} is a directory, not a .hew source file\n  \
                 hint: a package directory is built with `hew build {input}`"
            )));
        }
        read_source(documents, Path::new(input)).map_err(|e| {
            FrontendFailure::message_only(format!("Error: cannot read {input}: {e}"))
        })?
    };
    let input_dir = Path::new(input).parent().unwrap_or(Path::new("."));
    let project_dir = options
        .and_then(|options| options.project_dir.clone())
        .or_else(|| {
            input_dir
                .ancestors()
                .find(|dir| documents.is_file(&dir.join("hew.toml")))
                .map(Path::to_path_buf)
        })
        .unwrap_or_else(|| input_dir.to_path_buf());
    let (manifest_deps, package_name) = load_manifest_metadata_from(&project_dir, documents)?;
    Ok(ProjectContext {
        source,
        project_dir: project_dir.clone(),
        manifest_deps,
        package_name,
        locked_versions: if options.is_some_and(|options| options.ignore_lockfile) {
            None
        } else {
            load_lockfile_from(&project_dir, documents)?
        },
    })
}

pub(crate) fn project_context_for_program(
    source: &str,
    options: &FrontendOptions,
) -> Result<ProjectContext, FrontendFailure> {
    match &options.project_dir {
        Some(dir) => {
            let (manifest_deps, package_name) =
                load_manifest_metadata_from(dir, &options.documents)?;
            Ok(ProjectContext {
                source: source.into(),
                project_dir: dir.clone(),
                manifest_deps,
                package_name,
                locked_versions: if options.ignore_lockfile {
                    None
                } else {
                    load_lockfile_from(dir, &options.documents)?
                },
            })
        }
        None => Ok(ProjectContext {
            source: source.into(),
            project_dir: std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")),
            manifest_deps: None,
            package_name: None,
            locked_versions: None,
        }),
    }
}

/// The workspace release version. Development display identities also include
/// their Git count and commit. Every crate in the workspace shares this base.
pub const COMPILER_VERSION: &str = env!("CARGO_PKG_VERSION");

/// Whether a `[package] hew` compiler range admits this compiler. The one
/// reader of that range: the frontend, `hew pkg publish`, `hew check` and the
/// package resolver all ask it.
/// Ordinary ranges describe the compiler's feature version; explicit
/// prerelease bounds compare its full release version.
///
/// # Errors
///
/// Returns the parse error when `range` is not a semver range.
///
/// # Panics
///
/// Never: [`COMPILER_VERSION`] is the workspace's semver version.
pub fn compiler_supports(range: &str) -> Result<bool, semver::Error> {
    let range = semver::VersionReq::parse(range)?;
    let compiler =
        semver::Version::parse(COMPILER_VERSION).expect("the workspace version is semver");
    Ok(compiler_requirement_matches(&range, compiler))
}

/// Whether `range` ends before this compiler, so that the package was made for
/// an earlier Hew. A range that does not parse says nothing.
///
/// # Panics
///
/// Never: [`COMPILER_VERSION`] is the workspace's semver version.
#[must_use]
pub fn compiler_is_past(range: &str) -> bool {
    let compiler =
        semver::Version::parse(COMPILER_VERSION).expect("the workspace version is semver");
    semver::VersionReq::parse(range).is_ok_and(|range| compiler_exceeds(&range, compiler))
}

/// The release series, such as `0.15`, that a package with this `range` was
/// made for, when it is an earlier one than this compiler's.
///
/// # Panics
///
/// Never: [`COMPILER_VERSION`] is the workspace's semver version.
#[must_use]
pub fn earlier_series(range: &str) -> Option<String> {
    let compiler =
        semver::Version::parse(COMPILER_VERSION).expect("the workspace version is semver");
    series_before(&semver::VersionReq::parse(range).ok()?, &compiler)
}

fn series_before(range: &semver::VersionReq, compiler: &semver::Version) -> Option<String> {
    // Before 1.0 each minor release is a series of its own.
    let series = |major: u64, minor: u64| (major, if major == 0 { minor } else { 0 });
    let made_for = range
        .comparators
        .iter()
        .filter(|bound| !matches!(bound.op, semver::Op::Less | semver::Op::LessEq))
        .map(|bound| series(bound.major, bound.minor.unwrap_or(0)))
        .max()?;
    (made_for < series(compiler.major, compiler.minor)).then(|| match made_for {
        (0, minor) => format!("0.{minor}"),
        (major, _) => major.to_string(),
    })
}

fn compiler_requirement_matches(range: &semver::VersionReq, compiler: semver::Version) -> bool {
    range.matches(&compared_compiler(range, compiler))
}

fn compared_compiler(range: &semver::VersionReq, mut compiler: semver::Version) -> semver::Version {
    if range.comparators.iter().all(|bound| bound.pre.is_empty()) {
        compiler.pre = semver::Prerelease::EMPTY;
    }
    compiler
}

fn compiler_exceeds(range: &semver::VersionReq, compiler: semver::Version) -> bool {
    let compiler = compared_compiler(range, compiler);
    range.comparators.iter().any(|bound| {
        let start = semver::Version {
            major: bound.major,
            minor: bound.minor.unwrap_or(0),
            patch: bound.patch.unwrap_or(0),
            pre: bound.pre.clone(),
            build: semver::BuildMetadata::EMPTY,
        };
        // Every bound but `>` and `>=` ends somewhere, and a compiler that
        // misses it lies on the far side unless it comes before the start.
        !matches!(bound.op, semver::Op::Greater | semver::Op::GreaterEq)
            && !bound.matches(&compiler)
            && compiler >= start
    })
}

#[cfg(test)]
mod compiler_range_tests {
    #[test]
    fn a_range_that_ends_before_the_compiler_is_past() {
        for (requirement, compiler, past) in [
            (">=0.15.0, <0.16.0", "0.16.0", true),
            (">=0.15.0, <0.16.0", "0.16.0-rc1", true),
            (">=0.15.0, <0.16.0", "0.15.3", false),
            (">=0.15.0, <0.16.0", "0.14.0", false),
            ("^0.15", "0.16.0", true),
            ("^0.15", "0.14.0", false),
            ("=0.15.0", "0.15.1", true),
            ("~0.15.1", "0.15.0", false),
            ("<=0.15", "0.15.9", false),
            ("<=0.15", "0.16.0", true),
            (">=0.17.0", "0.16.0", false),
            ("*", "0.16.0", false),
        ] {
            let requirement = semver::VersionReq::parse(requirement).unwrap();
            let compiler = semver::Version::parse(compiler).unwrap();
            assert_eq!(
                super::compiler_exceeds(&requirement, compiler.clone()),
                past,
                "`{requirement}` with {compiler}"
            );
        }
    }

    #[test]
    fn a_package_belongs_to_the_series_of_its_lowest_version() {
        for (requirement, compiler, series) in [
            (">=0.15.0", "0.16.0-rc1", Some("0.15")),
            (">=0.15.2, <0.17.0", "0.16.0", Some("0.15")),
            ("^0.16", "0.16.3", None),
            (">=0.17.0", "0.16.0", None),
            ("<0.17.0", "0.16.0", None),
            ("*", "0.16.0", None),
            (">=0.18.0", "1.0.0", Some("0.18")),
            (">=1.0.0", "1.4.0", None),
            (">=1.2.0", "2.0.0", Some("1")),
        ] {
            let requirement = semver::VersionReq::parse(requirement).unwrap();
            let compiler = semver::Version::parse(compiler).unwrap();
            assert_eq!(
                super::series_before(&requirement, &compiler).as_deref(),
                series,
                "`{requirement}` with {compiler}"
            );
        }
    }

    #[test]
    fn feature_ranges_and_explicit_prerelease_bounds() {
        for (requirement, compiler, admitted) in [
            (">=0.9.3", "0.10.0-rc1", true),
            ("<0.10.0", "0.10.0-rc1", false),
            ("=0.9.3", "0.10.0-rc1", false),
            (">=0.10.0-rc2", "0.10.0-rc1", false),
            (">=0.10.0-rc1", "0.10.0-rc1", true),
            (">=0.10.0-rc2", "0.10.0", true),
            (">=0.9.3", "0.9.2", false),
        ] {
            let requirement = semver::VersionReq::parse(requirement).unwrap();
            let compiler = semver::Version::parse(compiler).unwrap();
            assert_eq!(
                super::compiler_requirement_matches(&requirement, compiler),
                admitted
            );
        }
    }
}

/// Hew language editions this build understands. Sources in a package whose
/// `hew.toml` names an edition outside this set are rejected before parsing.
pub const SUPPORTED_EDITIONS: &[&str] = &["2026"];

/// Edition assumed when `hew.toml` is absent or omits the `edition` field.
pub const DEFAULT_EDITION: &str = "2026";

const _: () = {
    let mut i = 0;
    let mut found = false;
    while i < SUPPORTED_EDITIONS.len() {
        let candidate = SUPPORTED_EDITIONS[i].as_bytes();
        let default = DEFAULT_EDITION.as_bytes();
        if candidate.len() == default.len() {
            let mut j = 0;
            let mut equal = true;
            while j < candidate.len() {
                if candidate[j] != default[j] {
                    equal = false;
                    break;
                }
                j += 1;
            }
            if equal {
                found = true;
                break;
            }
        }
        i += 1;
    }
    assert!(found, "DEFAULT_EDITION must appear in SUPPORTED_EDITIONS");
};

/// The edition used when `hew.toml` omits the `edition` field. During the
/// cutover this defaults to [`DEFAULT_EDITION`]; a future release will refuse
/// to load a manifest without an explicit `edition` line.
#[must_use]
pub fn default_edition() -> String {
    DEFAULT_EDITION.to_string()
}

#[derive(Debug, Deserialize)]
pub(crate) struct PackageSection {
    pub(crate) name: String,
    #[serde(default)]
    version: Option<String>,
    #[serde(default = "default_edition")]
    edition: String,
    #[serde(default)]
    hew: Option<String>,
}

/// A `hew.toml` dependency value: either a bare version string (`"^1.0"`) or a
/// table with additional options.
///
/// Single schema authority shared by `hew-compile` and `hew-pkg`.
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
#[serde(untagged)]
pub enum DepSpec {
    /// Shorthand: `"^1.0"`.
    Version(String),
    /// Table: `{ version = "^1.0", optional = true, features = ["tls"] }`.
    Table(DepTable),
}

impl<'de> Deserialize<'de> for DepSpec {
    /// Hand-written rather than `#[serde(untagged)]`: an untagged enum
    /// buffers the input and discards each variant's own error on failure,
    /// so a malformed table (e.g. the unquoted dotted key
    /// `hew.math.stats = "0.3"` nesting a bogus `math` field under
    /// `[dev-dependencies]`) surfaces only "data did not match any variant
    /// of untagged enum `DepSpec`" — it swallows `DepTable`'s
    /// `deny_unknown_fields` message entirely. Trying the string form
    /// first, then deserializing the table form directly, preserves that
    /// message instead of discarding it.
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        match toml::Value::deserialize(deserializer)? {
            toml::Value::String(s) => Ok(Self::Version(s)),
            other => DepTable::deserialize(other)
                .map(Self::Table)
                .map_err(serde::de::Error::custom),
        }
    }
}

impl PartialEq<&str> for DepSpec {
    fn eq(&self, other: &&str) -> bool {
        match self {
            Self::Version(v) => v == *other,
            Self::Table(t) => t.version == *other,
        }
    }
}

impl DepSpec {
    /// Return the version requirement string regardless of form.
    #[must_use]
    pub fn version_req(&self) -> &str {
        match self {
            Self::Version(v) => v,
            Self::Table(t) => &t.version,
        }
    }
}

impl fmt::Display for DepSpec {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.version_req())
    }
}

/// Table form of a `hew.toml` dependency specification.
///
/// Single schema authority shared by `hew-compile` and `hew-pkg`.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct DepTable {
    /// Semver version requirement (defaults to `"*"` for path dependencies).
    #[serde(default = "default_dependency_version")]
    pub version: String,
    /// If `true`, only included when a feature enables it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub optional: Option<bool>,
    /// Features to activate on this dependency.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub features: Option<Vec<String>>,
    /// Whether to include the dependency's default features (default: `true`).
    #[serde(
        default,
        rename = "default-features",
        skip_serializing_if = "Option::is_none"
    )]
    pub default_features: Option<bool>,
    /// Non-default registry name for this dependency.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub registry: Option<String>,
    /// Local path dependency (not publishable).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
}

fn default_dependency_version() -> String {
    "*".to_string()
}

#[derive(Debug, Deserialize)]
pub(crate) struct TomlManifest {
    pub(crate) package: Option<PackageSection>,
    #[serde(default)]
    dependencies: BTreeMap<String, DepSpec>,
    #[serde(default, rename = "dev-dependencies")]
    #[allow(
        dead_code,
        reason = "parsed through the shared DepSpec schema so dev-dependencies reject malformed entries identically to hew-pkg"
    )]
    dev_dependencies: BTreeMap<String, DepSpec>,
}

#[derive(Debug, Deserialize)]
struct HewTomlLock {
    #[serde(default)]
    package: Vec<LockedEntry>,
}

#[derive(Debug, Deserialize)]
struct LockedEntry {
    name: String,
    version: String,
}

fn read_optional_source(
    sources: &SourceSet,
    path: &Path,
) -> Result<Option<Arc<str>>, FrontendFailure> {
    match read_source(sources, path) {
        Ok(text) => Ok(Some(text)),
        // An optional project file is absent both when the directory does not
        // hold one and when the host has no filesystem to hold it: the browser
        // compiles a buffer with no project behind it, and wasm32 reports that
        // as `Unsupported` rather than `NotFound`.
        Err(err)
            if matches!(
                err.kind(),
                std::io::ErrorKind::NotFound | std::io::ErrorKind::Unsupported
            ) =>
        {
            Ok(None)
        }
        Err(err) => Err(FrontendFailure::message_only(format!(
            "Error: cannot read {}: {err}",
            path.display()
        ))),
    }
}

fn load_optional_toml_from<T: DeserializeOwned>(
    path: &Path,
    sources: &SourceSet,
) -> Result<Option<T>, FrontendFailure> {
    let Some(text) = read_optional_source(sources, path)? else {
        return Ok(None);
    };
    toml::from_str(&text).map(Some).map_err(|err| {
        FrontendFailure::message_only(format!("Error: cannot parse {}: {err}", path.display()))
    })
}

fn parse_manifest_text(path: &Path, text: &str) -> Result<TomlManifest, FrontendFailure> {
    let manifest: TomlManifest = toml::from_str(text).map_err(|err| {
        FrontendFailure::message_only(format!("Error: cannot parse {}: {err}", path.display()))
    })?;
    if let Some(package) = &manifest.package {
        if let Some(requirement) = &package.hew {
            let supported = compiler_supports(requirement).map_err(|error| {
                FrontendFailure::coded_message(
                    "E_COMPILER_VERSION",
                    format!(
                        "{} has an invalid package.hew requirement: {error}",
                        path.display()
                    ),
                )
            })?;
            if !supported {
                return Err(FrontendFailure::coded_message(
                    "E_COMPILER_VERSION",
                    format!(
                        "{} requires Hew {requirement}; this compiler implements Hew \
                         {COMPILER_VERSION}",
                        path.display()
                    ),
                ));
            }
        }
        if !SUPPORTED_EDITIONS.contains(&package.edition.as_str()) {
            return Err(FrontendFailure::message_only(format!(
                "Error: E_UNSUPPORTED_EDITION: {} declares edition = \"{}\", which this compiler does not support (supported: {:?})",
                path.display(),
                package.edition,
                SUPPORTED_EDITIONS
            )));
        }
    }
    Ok(manifest)
}

/// Validate `hew.toml` text with the frontend manifest loader (shared `DepSpec`
/// schema, `[package] hew` compatibility, and edition checks).
///
/// # Errors
///
/// Returns [`FrontendFailure`] when the manifest fails TOML parsing,
/// dependency-schema checks, compiler-version checks, or edition checks.
pub fn validate_manifest_text(text: &str) -> Result<(), FrontendFailure> {
    parse_manifest_text(Path::new("hew.toml"), text).map(|_| ())
}

#[cfg(test)]
fn load_manifest(dir: &Path) -> Result<Option<TomlManifest>, FrontendFailure> {
    load_manifest_from(dir, &EMPTY_DOCUMENTS)
}

pub(crate) fn load_manifest_from(
    dir: &Path,
    sources: &SourceSet,
) -> Result<Option<TomlManifest>, FrontendFailure> {
    let path = dir.join("hew.toml");
    let Some(text) = read_optional_source(sources, &path)? else {
        return Ok(None);
    };
    parse_manifest_text(&path, &text).map(Some)
}

pub(crate) fn verify_locked_project_package(
    check: &LockedPackageCheck,
    sources: &SourceSet,
) -> Result<(), FrontendFailure> {
    let Some(manifest) = load_manifest_from(&check.package_dir, sources)? else {
        return Err(FrontendFailure::message_only(format!(
            "Error: locked package `{}` resolved through `{}` is missing hew.toml\n  hint: run `hew pkg install` to refresh .hew/packages",
            check.name,
            check.package_dir.display()
        )));
    };
    let Some(package) = manifest.package else {
        return Err(FrontendFailure::message_only(format!(
            "Error: locked package `{}` resolved through `{}` has no [package] section\n  hint: run `hew pkg install` to refresh .hew/packages",
            check.name,
            check.package_dir.display()
        )));
    };
    if package.name != check.name || package.version.as_deref() != Some(check.version.as_str()) {
        let found = package.version.as_deref().map_or_else(
            || format!("{}@<missing-version>", package.name),
            |version| format!("{}@{version}", package.name),
        );
        return Err(FrontendFailure::message_only(format!(
            "Error: locked package `{}` resolved through `{}` does not match hew.lock (expected {}@{}, found {found})\n  hint: run `hew pkg install` to refresh .hew/packages",
            check.name,
            check.package_dir.display(),
            check.name,
            check.version
        )));
    }
    Ok(())
}

#[cfg(test)]
pub(crate) fn load_manifest_metadata(
    dir: &Path,
) -> Result<(Option<Vec<String>>, Option<String>), FrontendFailure> {
    load_manifest_metadata_from(dir, &EMPTY_DOCUMENTS)
}

pub(crate) fn load_manifest_metadata_from(
    dir: &Path,
    sources: &SourceSet,
) -> Result<(Option<Vec<String>>, Option<String>), FrontendFailure> {
    match load_manifest_from(dir, sources)? {
        Some(TomlManifest {
            package,
            dependencies,
            dev_dependencies: _,
        }) => Ok((
            Some(dependencies.into_keys().collect()),
            package.map(|package| package.name),
        )),
        None => Ok((None, None)),
    }
}

#[cfg(test)]
pub(crate) fn load_lockfile(dir: &Path) -> Result<Option<Vec<(String, String)>>, FrontendFailure> {
    load_lockfile_from(dir, &EMPTY_DOCUMENTS)
}

pub(crate) fn load_lockfile_from(
    dir: &Path,
    sources: &SourceSet,
) -> Result<Option<Vec<(String, String)>>, FrontendFailure> {
    let path = dir.join("hew.lock");
    let Some(lock) = load_optional_toml_from::<HewTomlLock>(&path, sources)? else {
        return Ok(None);
    };
    Ok(Some(
        lock.package
            .into_iter()
            .map(|entry| (entry.name, entry.version))
            .collect(),
    ))
}

#[cfg(test)]
pub(crate) fn load_package_name(dir: &Path) -> Result<Option<String>, FrontendFailure> {
    Ok(load_manifest(dir)?.and_then(|manifest| manifest.package.map(|package| package.name)))
}

#[cfg(test)]
pub(crate) fn load_dependencies(dir: &Path) -> Result<Option<Vec<String>>, FrontendFailure> {
    Ok(load_manifest(dir)?.map(|manifest| manifest.dependencies.into_keys().collect()))
}

#[cfg(test)]
mod schema_tests {
    use super::*;

    #[test]
    fn dep_table_accepts_hyphenated_default_features_and_rejects_underscore() {
        let manifest = parse_manifest_text(
            Path::new("hew.toml"),
            concat!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
                "\n[dependencies]\n",
                "pkg = { version = \"^1.0\", default-features = false }\n",
            ),
        )
        .expect("hyphenated default-features must be accepted");
        let DepSpec::Table(dep) = &manifest.dependencies["pkg"] else {
            panic!("expected table dependency");
        };
        assert_eq!(dep.default_features, Some(false));

        let err = validate_manifest_text(concat!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
            "\n[dependencies]\n",
            "pkg = { version = \"^1.0\", default_features = false }\n",
        ))
        .expect_err("underscore default_features must be rejected");
        assert!(
            err.message.contains("default_features"),
            "expected unknown field name in diagnostic: {}",
            err.message
        );
    }

    #[test]
    fn dep_spec_preserves_unknown_field_diagnostic_for_table_and_dotted_keys() {
        for (toml, expected_field) in [
            (
                "[dependencies]\npkg = { version = \"^1.0\", bogus = true }\n",
                "bogus",
            ),
            ("[dependencies]\nhew.math.stats = \"0.3\"\n", "math"),
            ("[dev-dependencies]\nhew.math.stats = \"0.3\"\n", "math"),
        ] {
            let err = validate_manifest_text(toml).expect_err("unknown field must be rejected");
            assert!(
                err.message.contains(expected_field),
                "{toml}: expected `{expected_field}` in error: {}",
                err.message
            );
        }
    }

    #[test]
    fn default_edition_is_supported() {
        assert!(SUPPORTED_EDITIONS.contains(&DEFAULT_EDITION));
        assert_eq!(default_edition(), DEFAULT_EDITION);
    }
}
