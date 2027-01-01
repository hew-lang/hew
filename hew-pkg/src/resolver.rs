//! Semver version resolution for Hew package dependencies.
//!
//! Provides version requirement parsing with package-manager-specific rules and resolution
//! of manifest dependencies against the installed package registry.

// The `ManifestRead` variant embeds `manifest::ManifestError` (~136 bytes).
// Boxing it would add indirection on every error path for minimal gain in a CLI
// tool, so we suppress the lint at module level.
#![allow(
    clippy::result_large_err,
    reason = "ManifestError variant is large but boxing adds unnecessary indirection"
)]

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::hash::{Hash as _, Hasher as _};
use std::path::{Path, PathBuf};

use crate::index::IndexEntry;
use crate::manifest::{self, DepSpec, HewManifest};
use crate::package_name;
use crate::registry::Registry;

/// A dependency that could not be resolved locally.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedDep {
    /// Fully qualified package name.
    pub package: String,
    /// Every version requirement currently imposed on the package.
    pub requirements: Vec<String>,
    /// Canonical identity of the registry required for this package.
    pub registry: String,
    /// Config selector used to construct the client, if this is a named source.
    pub registry_selector: Option<String>,
}

/// A resolved package in the dependency graph.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedPackage {
    /// The exact selected version.
    pub version: String,
    /// All version requirements unified for this package.
    pub requirements: Vec<String>,
    /// The root manifest's direct requirement, if this is a direct dependency.
    pub direct_requirement: Option<String>,
    /// Location from which this package is materialized.
    pub source: PackageSource,
    /// Manifest spelling of a direct path dependency, for lockfile freshness.
    pub direct_path: Option<String>,
}

/// Source selected for a resolved package.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PackageSource {
    /// A package version in the global registry cache.
    Registry {
        /// Canonical source identity.
        registry: String,
    },
    /// An explicitly published local cache generation in a registry scope.
    Local {
        /// Cache lookup scope; this is not verified remote provenance.
        registry: String,
    },
    /// A package rooted at the given local directory.
    Path(PathBuf),
}

impl fmt::Display for PackageSource {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Registry { registry } => write!(f, "the registry {registry}"),
            Self::Local { registry } => write!(f, "the local copy of {registry}"),
            Self::Path(path) => write!(f, "{}", hew_compile::portable_path(path)),
        }
    }
}

/// Errors that can occur during version resolution.
#[derive(Debug)]
pub enum ResolveError {
    /// The version requirement string could not be parsed.
    InvalidVersionReq {
        /// The original input string.
        input: String,
        /// The underlying parse error.
        source: semver::Error,
    },
    /// The package name is not safe to resolve as a registry package.
    InvalidPackageName {
        /// The invalid package name.
        package: String,
    },
    /// No installed version matches the requirement.
    NoMatchingVersion {
        /// The package that was requested.
        package: String,
        /// The requirement string that could not be satisfied.
        requirement: String,
    },
    /// An installed package manifest could not be read.
    ManifestRead {
        /// The package whose manifest could not be read.
        package: String,
        /// The selected version.
        version: String,
        /// The underlying manifest error.
        source: manifest::ManifestError,
    },
    /// A local dependency path does not exist or is not a directory.
    PathDependencyNotFound {
        /// Dependency name from the parent manifest.
        package: String,
        /// Fully resolved local path.
        path: PathBuf,
    },
    /// A local dependency manifest could not be read.
    PathManifestRead {
        /// Dependency name from the parent manifest.
        package: String,
        /// Fully resolved local path.
        path: PathBuf,
        /// Underlying manifest error.
        source: manifest::ManifestError,
    },
    /// A local package's declared name differs from its dependency key.
    PathPackageNameMismatch {
        /// Dependency name from the parent manifest.
        package: String,
        /// Name declared by the local package.
        declared: String,
        /// Fully resolved local path.
        path: PathBuf,
    },
    /// A local package version does not satisfy all active requirements.
    PathVersionMismatch {
        /// Dependency name from the parent manifest.
        package: String,
        /// Version declared by the local package.
        version: String,
        /// Active version requirements.
        requirements: Vec<String>,
        /// Fully resolved local path.
        path: PathBuf,
    },
    /// The graph refers to one package name through incompatible sources.
    ConflictingSources {
        /// Conflicting package name.
        package: String,
        /// First source identity.
        first: PackageSource,
        /// Conflicting source identity.
        second: PackageSource,
    },
    /// A registry-origin manifest contains a forbidden path dependency.
    RegistryPathDependency {
        /// Registry package declaring the dependency.
        package: String,
        /// Dependency key.
        dependency: String,
        /// Untrusted path spelling from the manifest.
        path: String,
    },
    /// A dependency table combines mutually exclusive path and registry fields.
    PathAndRegistry {
        /// Dependency key.
        package: String,
    },
    /// A manifest refers to an unconfigured named registry.
    UnknownRegistry {
        /// Unknown selector.
        registry: String,
    },
    /// The selected dependency graph contains a cycle.
    CircularDependency {
        /// The cycle path, with the start node repeated at the end.
        cycle: Vec<String>,
    },
    /// One or more dependencies could not be resolved locally.
    UnresolvableDeps {
        /// Each unresolved package along with all active requirements.
        failures: Vec<UnresolvedDep>,
    },
    /// A requirement on a workspace member does not admit its version.
    WorkspaceRequirement(crate::workspace::WorkspaceError),
    /// No package version matching the requirements supports the running
    /// compiler, or the newest one was made for an earlier compiler.
    CompilerRange {
        /// The requested package.
        package: String,
        /// The requirements the excluded versions matched.
        requirements: Vec<String>,
        /// Each excluded `(version, hew range)`, newest first. When the last
        /// range ends before this compiler, older versions were not tried.
        excluded: Vec<(String, String)>,
    },
    /// A registry did not supply a package or its versions.
    Registry(Box<crate::failure::Failure>),
    /// The search for versions that fit together was given up.
    SearchLimitExceeded {
        /// How many conflicts the search met.
        limit: usize,
        /// The conflict that it tried to avoid.
        conflict: Option<Box<ResolveError>>,
    },
}

#[expect(
    clippy::too_many_lines,
    reason = "the exhaustive diagnostic mapping keeps every resolver error precise"
)]
impl fmt::Display for ResolveError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidVersionReq { input, source } => {
                write!(f, "invalid version requirement `{input}`: {source}")
            }
            Self::InvalidPackageName { package } => {
                f.write_str(&package_name::invalid_message(package))
            }
            Self::NoMatchingVersion {
                package,
                requirement,
            } => {
                write!(
                    f,
                    "no installed version of `{package}` matches `{requirement}`"
                )
            }
            Self::ManifestRead {
                package,
                version,
                source,
            } => {
                write!(
                    f,
                    "cannot read installed manifest for `{package}@{version}`: {source}"
                )
            }
            Self::PathDependencyNotFound { package, path } => write!(
                f,
                "path dependency `{package}` was not found at `{}`",
                hew_compile::portable_path(path)
            ),
            Self::PathManifestRead {
                package,
                path,
                source,
            } => write!(
                f,
                "cannot read path dependency `{package}` at `{}`: {source}",
                hew_compile::portable_path(path)
            ),
            Self::PathPackageNameMismatch {
                package,
                declared,
                path,
            } => write!(
                f,
                "path dependency `{package}` at `{}` declares package name `{declared}`",
                hew_compile::portable_path(path)
            ),
            Self::PathVersionMismatch {
                package,
                version,
                requirements,
                path,
            } => write!(
                f,
                "path dependency `{package}` at `{}` has version `{version}`, which does not match [{}]",
                hew_compile::portable_path(path),
                requirements.join(", ")
            ),
            Self::ConflictingSources {
                package,
                first,
                second,
            } => {
                write!(
                    f,
                    "`{package}` is requested from both {first} and {second}; choose one for the \
                     whole program by adding it to your own dependencies, such as `{package} = {{ \
                     path = \"…\" }}`"
                )
            }
            Self::RegistryPathDependency {
                package,
                dependency,
                path,
            } => write!(
                f,
                "registry package `{package}` contains forbidden path dependency `{dependency}` with path `{path}`"
            ),
            Self::PathAndRegistry { package } => write!(
                f,
                "dependency `{package}` cannot specify both `path` and `registry`"
            ),
            Self::UnknownRegistry { registry } => {
                write!(f, "dependency refers to unknown registry `{registry}`")
            }
            Self::CircularDependency { cycle } => {
                write!(f, "circular dependency detected: {}", cycle.join(" -> "))
            }
            Self::UnresolvableDeps { failures } => {
                write!(f, "unresolvable dependencies:")?;
                for failure in failures {
                    write!(
                        f,
                        "\n  {} [{}]",
                        failure.package,
                        failure.requirements.join(", ")
                    )?;
                }
                Ok(())
            }
            Self::WorkspaceRequirement(error) => error.fmt(f),
            Self::CompilerRange {
                package,
                requirements,
                excluded,
            } => {
                write!(
                    f,
                    "E_PKG_COMPILER_RANGE: no version of `{package}` matching [{}] supports \
                     this compiler ({}):",
                    requirements.join(", "),
                    hew_compile::COMPILER_VERSION
                )?;
                for (version, range) in excluded {
                    write!(f, "\n  {package}@{version} requires hew `{range}`")?;
                }
                if excluded
                    .last()
                    .is_some_and(|(_, range)| hew_compile::compiler_is_past(range))
                {
                    write!(
                        f,
                        "\n  help: `{package}` was made for an earlier Hew. It needs a version for \
                         Hew {}, or use a Hew version that it supports.",
                        hew_compile::COMPILER_VERSION
                    )?;
                }
                Ok(())
            }
            Self::Registry(failure) => f.write_str(&failure.message),
            Self::SearchLimitExceeded { limit, conflict } => {
                write!(
                    f,
                    "found no versions that fit together before giving up after {limit} conflicts; \
                     a narrower requirement in hew.toml leaves fewer versions to try"
                )?;
                match conflict {
                    Some(conflict) => write!(f, "\n  the first one: {conflict}"),
                    None => Ok(()),
                }
            }
        }
    }
}

impl std::error::Error for ResolveError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::InvalidVersionReq { source, .. } => Some(source),
            Self::ManifestRead { source, .. } | Self::PathManifestRead { source, .. } => {
                Some(source)
            }
            Self::NoMatchingVersion { .. }
            | Self::InvalidPackageName { .. }
            | Self::PathDependencyNotFound { .. }
            | Self::PathPackageNameMismatch { .. }
            | Self::PathVersionMismatch { .. }
            | Self::ConflictingSources { .. }
            | Self::RegistryPathDependency { .. }
            | Self::PathAndRegistry { .. }
            | Self::UnknownRegistry { .. }
            | Self::CircularDependency { .. }
            | Self::UnresolvableDeps { .. }
            | Self::CompilerRange { .. }
            | Self::WorkspaceRequirement(_)
            | Self::Registry(_)
            | Self::SearchLimitExceeded { .. } => None,
        }
    }
}

impl ResolveError {
    /// Whether a package could not be fetched or read, which choosing another
    /// version would only hide.
    fn is_about_a_copy(&self) -> bool {
        matches!(
            self,
            Self::Registry(_) | Self::ManifestRead { .. } | Self::RegistryPathDependency { .. }
        )
    }
}

/// A parsed semver version requirement.
///
/// Wraps [`semver::VersionReq`] with package-manager-specific parsing rules:
/// - `"*"` matches any version
/// - Bare versions like `"1.0"` or `"1.0.0"` are treated as **exact** matches
/// - Prefixed versions (`"^1.0"`, `"~1.0"`, `">=1.0"`) use standard semver semantics
/// - Two-part versions are normalized to three parts (e.g. `"1.0"` → `"1.0.0"`)
#[derive(Debug)]
pub struct VersionReq {
    inner: semver::VersionReq,
}

impl VersionReq {
    /// Parse a version requirement string.
    ///
    /// # Errors
    ///
    /// Returns [`ResolveError::InvalidVersionReq`] if the string cannot be
    /// parsed as a valid semver requirement.
    pub fn parse(input: &str) -> Result<Self, ResolveError> {
        let trimmed = input.trim();

        if trimmed == "*" {
            return Ok(Self {
                inner: semver::VersionReq::STAR,
            });
        }

        let version = trimmed.trim_start_matches(['^', '~', '>', '<', '=']);
        let operator = match &trimmed[..trimmed.len() - version.len()] {
            // Bare version → exact match.
            "" => "=",
            operator => operator,
        };
        let req_str = format!("{operator}{}", normalize_version(version.trim()));

        let inner =
            semver::VersionReq::parse(&req_str).map_err(|e| ResolveError::InvalidVersionReq {
                input: input.to_string(),
                source: e,
            })?;
        Ok(Self { inner })
    }

    /// Returns `true` if `version` satisfies this requirement.
    #[must_use]
    pub fn matches(&self, version: &semver::Version) -> bool {
        self.inner.matches(version)
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
struct PackageState {
    requirements: BTreeSet<String>,
    direct_requirement: Option<String>,
    requested_features: BTreeSet<String>,
    use_default_features: bool,
    registry_selector: Option<String>,
    source: Option<PackageSource>,
    direct_path: Option<String>,
}

#[derive(Debug, Clone)]
struct DepRequest {
    name: String,
    requirement: String,
    direct_requirement: Option<String>,
    features: BTreeSet<String>,
    use_default_features: bool,
    registry_selector: Option<String>,
    source: PackageSource,
    direct_path: Option<String>,
}

#[derive(Debug, Clone, Default)]
struct ActiveFeatures {
    enabled_optional_dependencies: BTreeSet<String>,
}

struct CachedManifest {
    manifest: HewManifest,
    root: PathBuf,
}

/// Registry identities available while resolving one dependency graph, plus
/// the workspace members that stand in for registry packages of their name.
#[derive(Debug, Clone)]
pub struct RegistrySources {
    default_registry: String,
    default_selector: Option<String>,
    named: BTreeMap<String, String>,
    workspace_members: BTreeMap<String, WorkspaceMember>,
    /// The local packages that the root manifest names by path. They stand in
    /// for packages of their name throughout the graph.
    root_paths: BTreeMap<String, PathBuf>,
    /// The version to keep of each registry package, by registry and name,
    /// for as long as every requirement admits it.
    kept: BTreeMap<(String, String), semver::Version>,
}

/// A workspace member as the resolver sees it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WorkspaceMember {
    /// Canonical member directory.
    pub dir: PathBuf,
    /// The member's version.
    pub version: String,
}

impl RegistrySources {
    /// Construct source identities for the CLI-selected default and all named
    /// registries configured for explicit dependency selectors.
    #[must_use]
    pub fn new(
        default_registry: String,
        default_selector: Option<String>,
        named: BTreeMap<String, String>,
    ) -> Self {
        Self {
            default_registry,
            default_selector,
            named,
            workspace_members: BTreeMap::new(),
            root_paths: BTreeMap::new(),
            kept: BTreeMap::new(),
        }
    }

    /// Resolve a plain requirement on a member of `workspace` to that
    /// member's directory instead of a registry. An explicit `path` or
    /// `registry` keeps its declared source.
    #[must_use]
    pub fn with_workspace(mut self, workspace: &crate::workspace::Workspace) -> Self {
        self.workspace_members = workspace
            .members
            .iter()
            .map(|member| {
                (
                    member.name().to_string(),
                    WorkspaceMember {
                        dir: member.dir.clone(),
                        version: member.version().to_string(),
                    },
                )
            })
            .collect();
        self
    }

    /// Keep the registry packages of `lock` at their versions, except
    /// `updated`, for as long as every requirement admits them.
    #[must_use]
    pub fn keeping(mut self, lock: &crate::lockfile::LockFile, updated: Option<&str>) -> Self {
        self.kept = lock
            .packages
            .iter()
            .filter(|package| Some(package.name.as_str()) != updated)
            .filter_map(|package| {
                let version = semver::Version::parse(&package.version).ok()?;
                Some(((package.registry.clone()?, package.name.clone()), version))
            })
            .collect();
        self
    }

    /// The version of `package` that this graph keeps, if there is one.
    pub(crate) fn kept(&self, registry: &str, package: &str) -> Option<&semver::Version> {
        self.kept.get(&(registry.to_owned(), package.to_owned()))
    }

    /// Use the packages that `manifest`, the root's at `root`, names by path
    /// for every request of their name.
    fn with_root_paths(&self, manifest: &HewManifest, root: &Path) -> Result<Self, ResolveError> {
        let mut sources = self.clone();
        for (name, spec) in &manifest.dependencies {
            if let Some(path) = dependency_path(spec) {
                sources
                    .root_paths
                    .insert(name.clone(), local_directory(name, root, path)?);
            }
        }
        Ok(sources)
    }

    /// The workspace member named `name`, if this graph has one.
    #[must_use]
    pub fn workspace_member(&self, name: &str) -> Option<&WorkspaceMember> {
        self.workspace_members.get(name)
    }

    /// Each workspace member's name and the path a lockfile in `project_root`
    /// records for it.
    #[must_use]
    pub fn workspace_lock_paths(&self, project_root: &Path) -> BTreeMap<String, String> {
        self.workspace_members
            .iter()
            .map(|(name, member)| (name.clone(), workspace_lock_path(project_root, &member.dir)))
            .collect()
    }

    /// Construct the compiled-in default source without named registries.
    #[must_use]
    pub fn default_source() -> Self {
        Self::new(
            crate::config::default_registry_identity(),
            None,
            BTreeMap::new(),
        )
    }

    /// Canonical identity used for root and local dependencies without a selector.
    #[must_use]
    pub fn default_registry(&self) -> &str {
        &self.default_registry
    }

    /// Configured selector used for the default source, if named.
    #[must_use]
    pub fn default_selector(&self) -> Option<&str> {
        self.default_selector.as_deref()
    }

    /// Configured named source identities.
    #[must_use]
    pub fn named(&self) -> &BTreeMap<String, String> {
        &self.named
    }

    fn resolve(
        &self,
        selector: Option<&str>,
        inherited: Option<(&str, Option<&str>)>,
    ) -> Result<(String, Option<String>), ResolveError> {
        if let Some(selector) = selector {
            let identity =
                self.named
                    .get(selector)
                    .ok_or_else(|| ResolveError::UnknownRegistry {
                        registry: selector.to_string(),
                    })?;
            return Ok((identity.clone(), Some(selector.to_string())));
        }
        if let Some((identity, selector)) = inherited {
            return Ok((
                identity.to_string(),
                selector.map(std::string::ToString::to_string),
            ));
        }
        Ok((self.default_registry.clone(), self.default_selector.clone()))
    }
}

/// A version of a package that a registry offers.
#[derive(Debug, Clone)]
pub(crate) struct OfferedVersion {
    pub(crate) version: semver::Version,
    /// The compiler range, where the registry tells it without the package.
    pub(crate) hew: Option<String>,
}

/// Where a graph's registry packages come from.
pub(crate) trait Packages {
    /// Every version of `package` that the graph may use.
    fn versions(
        &mut self,
        registry: &str,
        selector: Option<&str>,
        package: &str,
    ) -> Result<Vec<OfferedVersion>, ResolveError>;

    /// The directory that holds one of those versions.
    fn directory(
        &mut self,
        registry: &str,
        package: &str,
        version: &str,
    ) -> Result<PathBuf, ResolveError>;
}

/// Packages that are on disk already.
struct Installed<'a> {
    registry: &'a Registry,
    versions: BTreeMap<(String, String), Vec<semver::Version>>,
    /// The only directories to use, by registry, name and version.
    pinned: Option<&'a BTreeMap<(String, String, String), PathBuf>>,
}

impl<'a> Installed<'a> {
    fn cached(
        registry: &'a Registry,
        sources: &RegistrySources,
        confirmed: Option<&BTreeMap<(String, String), BTreeSet<String>>>,
    ) -> Self {
        Self {
            registry,
            versions: available_versions(registry, sources, confirmed),
            pinned: None,
        }
    }

    fn pinned(
        registry: &'a Registry,
        paths: &'a BTreeMap<(String, String, String), PathBuf>,
    ) -> Self {
        let mut versions = BTreeMap::<(String, String), Vec<semver::Version>>::new();
        for (registry, name, version) in paths.keys() {
            if let Ok(version) = semver::Version::parse(version) {
                versions
                    .entry((registry.clone(), name.clone()))
                    .or_default()
                    .push(version);
            }
        }
        Self {
            registry,
            versions,
            pinned: Some(paths),
        }
    }
}

impl Packages for Installed<'_> {
    fn versions(
        &mut self,
        registry: &str,
        _selector: Option<&str>,
        package: &str,
    ) -> Result<Vec<OfferedVersion>, ResolveError> {
        let versions = self
            .versions
            .get(&(registry.to_owned(), package.to_owned()));
        Ok(versions
            .into_iter()
            .flatten()
            .map(|version| OfferedVersion {
                version: version.clone(),
                hew: None,
            })
            .collect())
    }

    fn directory(
        &mut self,
        registry: &str,
        package: &str,
        version: &str,
    ) -> Result<PathBuf, ResolveError> {
        Ok(self.pinned.map_or_else(
            || self.registry.package_dir_for(registry, package, version),
            |paths| {
                paths
                    .get(&(registry.to_owned(), package.to_owned(), version.to_owned()))
                    .expect("a pinned version has a path")
                    .clone()
            },
        ))
    }
}

/// Chooses a version of every package in a graph.
///
/// Each package gets the highest version that all its requesters admit, if the
/// graph has such an answer. Otherwise a search tries lower versions, and the
/// graph is refused only when no combination fits.
struct Resolver<'a> {
    packages: &'a mut dyn Packages,
    registry_sources: &'a RegistrySources,
    root: &'a Path,
    /// The root package's name, the requester of its direct dependencies.
    root_name: &'a str,
    manifest_cache: BTreeMap<(PackageSource, String, String), CachedManifest>,
}

/// Packages whose chosen versions rule an answer out together.
type Conflict = BTreeSet<String>;
type Resolved = BTreeMap<String, ResolvedPackage>;

/// One walk of the graph from the root.
#[derive(Default)]
struct Walk {
    /// What the packages met in the previous walk ask of each other.
    previous: BTreeMap<String, PackageState>,
    /// What the packages met in this walk ask of each other.
    states: BTreeMap<String, PackageState>,
    /// The version chosen for each package, or `None` when there is none.
    selected: BTreeMap<String, Option<String>>,
    /// The first error. It stands only if the walk repeats the previous one:
    /// until then it can come from a version that is not in the answer.
    error: Option<ResolveError>,
    /// The search to take versions from. Without it each package gets the
    /// highest one that fits.
    search: Option<Search>,
}

/// A search through the versions of every package. The versions decided on are
/// fixed, so what the packages ask of each other only grows from walk to walk,
/// and the first conflict ends the walk.
#[derive(Default)]
struct Search {
    decisions: Vec<Decision>,
    /// Versions that no answer contains, by registry, name and version.
    dead: BTreeSet<(String, String, String)>,
    /// What each package's requesters ask of it. `None` is the root.
    requesters: BTreeMap<String, BTreeMap<Option<String>, String>>,
    /// Packages whose dependencies depend on what features they are asked for.
    with_features: BTreeSet<String>,
    conflict: Option<Conflict>,
    /// The first error that no other version of the same package avoids.
    first_error: Option<ResolveError>,
    /// The first package that a later requirement left without a version.
    first_clash: Option<UnresolvedDep>,
}

struct Decision {
    package: String,
    version: String,
    /// The versions to try after this one.
    rest: std::collections::VecDeque<OfferedVersion>,
    state: PackageState,
    /// Each requirement known when the package was met, and who made it.
    asked: Vec<(String, Conflict)>,
    /// Why the versions tried before this one failed.
    conflict: Conflict,
}

impl<'a> Resolver<'a> {
    /// How many conflicts a search may meet before it gives up.
    const MAX_CONFLICTS: usize = 2000;

    fn new(
        packages: &'a mut dyn Packages,
        registry_sources: &'a RegistrySources,
        root: &'a Path,
        root_name: &'a str,
    ) -> Self {
        Self {
            packages,
            registry_sources,
            root,
            root_name,
            manifest_cache: BTreeMap::new(),
        }
    }

    fn resolve(mut self, manifest: &HewManifest) -> Result<Resolved, ResolveError> {
        let requests = root_requests(manifest, self.root, self.registry_sources)?;
        let refusal = match self.settle(&requests, None)? {
            Some(walk) => match walk.finish() {
                Ok(resolved) => return Ok(resolved),
                Err(error) if error.is_about_a_copy() => return Err(error),
                Err(error) => Some(error),
            },
            None => None,
        };
        match self.search(&requests)? {
            Ok(resolved) => Ok(resolved),
            Err(ResolveError::SearchLimitExceeded { limit, conflict }) => {
                Err(ResolveError::SearchLimitExceeded {
                    limit,
                    conflict: refusal.map(Box::new).or(conflict),
                })
            }
            Err(conflict) => Err(refusal.unwrap_or(conflict)),
        }
    }

    /// Walk the graph until a walk repeats the previous one. Each walk works
    /// with the requirements that the previous one met, so a requirement counts
    /// only while the version that makes it is chosen. `None` means that the
    /// walks go round in circles, which takes packages with versions that
    /// depend on each other.
    fn settle(
        &mut self,
        requests: &[DepRequest],
        mut search: Option<Search>,
    ) -> Result<Option<Walk>, ResolveError> {
        const MAX_WALKS: usize = 1024;

        // The root's own requirements are known from the start, so no version
        // that it rules out is fetched.
        let mut previous = BTreeMap::<String, PackageState>::new();
        for request in requests {
            previous
                .entry(request.name.clone())
                .or_default()
                .add(request)?;
            if let Some(search) = &mut search {
                let asked = search.requesters.entry(request.name.clone()).or_default();
                asked.insert(None, request.requirement.clone());
            }
        }
        let mut earlier = BTreeSet::new();
        loop {
            // Walks of a search can't circle: they only add to each other.
            if search.is_none() {
                let mut hasher = std::hash::DefaultHasher::new();
                previous.hash(&mut hasher);
                if earlier.len() == MAX_WALKS || !earlier.insert(hasher.finish()) {
                    return Ok(None);
                }
            }
            let mut walk = Walk {
                previous,
                search,
                ..Walk::default()
            };
            self.visit_all(&mut walk, requests.to_vec(), &mut Vec::new())?;
            if walk.met_conflict() || walk.states == walk.previous {
                return Ok(Some(walk));
            }
            search = walk.search;
            previous = walk.states;
        }
    }

    /// Find versions that fit together, trying higher ones first. Versions that
    /// have no part in a conflict are not varied to avoid it. The inner error
    /// says why there is no answer.
    fn search(
        &mut self,
        requests: &[DepRequest],
    ) -> Result<Result<Resolved, ResolveError>, ResolveError> {
        let mut search = Search::default();
        for _ in 0..Self::MAX_CONFLICTS {
            let mut walk = self
                .settle(requests, Some(search))?
                .expect("walks of a search do not circle");
            search = walk.search.take().expect("the walk had a search");
            let conflict = match search.conflict.take() {
                Some(conflict) => conflict,
                None => match self.outdated(&search, &walk)? {
                    None => return Ok(Ok(walk.finish()?)),
                    Some(error) => {
                        search.first_error.get_or_insert(error);
                        // Any other package could ask for less.
                        let packages = search.decisions.iter();
                        packages.map(|decision| decision.package.clone()).collect()
                    }
                },
            };
            if !self.avoid(&mut search, conflict)? {
                return Ok(Err(search.first_error.unwrap_or_else(|| {
                    ResolveError::UnresolvableDeps {
                        failures: search.first_clash.into_iter().collect(),
                    }
                })));
            }
        }
        Ok(Err(ResolveError::SearchLimitExceeded {
            limit: Self::MAX_CONFLICTS,
            conflict: search.first_error.map(Box::new),
        }))
    }

    /// Change the latest decision that `conflict` is about. `false` means that
    /// none is left to change.
    fn avoid(&mut self, search: &mut Search, mut conflict: Conflict) -> Result<bool, ResolveError> {
        while let Some(index) = search
            .decisions
            .iter()
            .rposition(|decision| conflict.contains(&decision.package))
        {
            search.decisions.truncate(index + 1);
            let mut decision = search.decisions.pop().expect("the index is in the list");
            conflict.remove(&decision.package);
            if conflict.is_empty() {
                let version = decision.version.clone();
                search
                    .dead
                    .insert(decision.state.release(&decision.package, version));
            }
            decision.conflict.append(&mut conflict);
            if self.advance(search, &mut decision)? {
                search.decisions.push(decision);
                // What the dropped versions asked for does not count.
                search.requesters.clear();
                return Ok(true);
            }
            conflict = self.exhausted(search, decision)?;
        }
        Ok(false)
    }

    /// Move `decision` to the next version that an answer could contain.
    fn advance(
        &mut self,
        search: &mut Search,
        decision: &mut Decision,
    ) -> Result<bool, ResolveError> {
        let source = decision.state.source.clone();
        let source = source.expect("a visited package has a source");
        while let Some(offered) = decision.rest.pop_front() {
            let release = decision
                .state
                .release(&decision.package, offered.version.to_string());
            if search.dead.contains(&release) {
                continue;
            }
            match self.compiler_range(&decision.package, &offered, &source) {
                Ok(range) if compiler_admits(range.as_deref()) => {
                    decision.version = release.2;
                    return Ok(true);
                }
                Ok(_) => {}
                Err(error) if error.is_about_a_copy() => return Err(error),
                Err(error) => {
                    search.first_error.get_or_insert(error);
                }
            }
            search.dead.insert(release);
        }
        Ok(false)
    }

    /// Why no version of a package is left: one requester whose requirement
    /// alone admits only dead versions, or else everything that had a part.
    fn exhausted(
        &mut self,
        search: &mut Search,
        decision: Decision,
    ) -> Result<Conflict, ResolveError> {
        let Decision {
            package,
            state,
            asked,
            mut conflict,
            ..
        } = decision;
        self.note_conflict(search, &package, &state)?;
        let offered = self.packages.versions(
            state.registry(),
            state.registry_selector.as_deref(),
            &package,
        )?;
        for (requirement, by) in &asked {
            let requirement = VersionReq::parse(requirement)?;
            let alive = offered.iter().any(|offered| {
                let version = offered.version.to_string();
                requirement.matches(&offered.version)
                    && !search.dead.contains(&state.release(&package, version))
            });
            if !alive {
                return Ok(by.clone());
            }
        }
        for (_, by) in asked {
            conflict.extend(by);
        }
        Ok(conflict)
    }

    /// Keep why `package` has no version, for the report if nothing fits.
    fn note_conflict(
        &mut self,
        search: &mut Search,
        package: &str,
        state: &PackageState,
    ) -> Result<(), ResolveError> {
        if search.first_error.is_none() {
            search.first_error = match self.highest_version(package, state) {
                Ok(Some(_)) => None,
                Ok(None) => Some(ResolveError::UnresolvableDeps {
                    failures: vec![state.unresolved(package)],
                }),
                Err(error) if error.is_about_a_copy() => return Err(error),
                Err(error) => Some(error),
            };
        }
        search
            .first_clash
            .get_or_insert_with(|| state.unresolved(package));
        Ok(())
    }

    /// Decide on the first version of `package` to try, if there is one.
    fn decide(
        &mut self,
        search: &mut Search,
        package: &str,
        state: &PackageState,
    ) -> Result<Option<String>, ResolveError> {
        let asked: Vec<_> = search.requesters[package]
            .iter()
            .map(|(requester, requirement)| {
                (requirement.clone(), search.decided(requester.as_ref()))
            })
            .collect();
        let mut state = state.clone();
        state.requirements = asked.iter().map(|(text, _)| text.clone()).collect();
        let mut candidates = self.candidates(package, &state)?;
        // Stable, so the others stay in order behind the version to keep.
        let kept = self.registry_sources.kept(state.registry(), package);
        candidates.sort_by_key(|offered| Some(&offered.version) != kept);
        let mut decision = Decision {
            package: package.to_owned(),
            version: String::new(),
            rest: candidates.into(),
            state,
            asked,
            conflict: Conflict::new(),
        };
        if self.advance(search, &mut decision)? {
            let version = decision.version.clone();
            search.decisions.push(decision);
            return Ok(Some(version));
        }
        search.conflict = Some(self.exhausted(search, decision)?);
        Ok(None)
    }

    /// Visit every request, until a search meets a conflict. Otherwise only a
    /// registry's failure ends the walk early.
    fn visit_all(
        &mut self,
        walk: &mut Walk,
        requests: Vec<DepRequest>,
        path: &mut Vec<String>,
    ) -> Result<(), ResolveError> {
        for request in requests {
            let package = request.name.clone();
            match self.visit(walk, request, path) {
                Ok(()) => {}
                Err(error @ ResolveError::Registry(_)) => return Err(error),
                Err(error) if walk.search.is_some() && error.is_about_a_copy() => {
                    return Err(error);
                }
                Err(error) => {
                    if let Some(search) = &mut walk.search {
                        let on_path = path.iter().cloned().map(Some);
                        let asking = search.requesters.get(&package).into_iter().flatten();
                        let involved: Vec<_> = on_path
                            .chain(asking.map(|(requester, _)| requester.clone()))
                            .chain([Some(package)])
                            .collect();
                        let conflict = involved
                            .iter()
                            .flat_map(|name| search.decided(name.as_ref()));
                        search.conflict = Some(conflict.collect());
                        search.first_error.get_or_insert(error);
                    } else {
                        walk.error.get_or_insert(error);
                    }
                }
            }
            if walk.met_conflict() {
                break;
            }
        }
        Ok(())
    }

    fn visit(
        &mut self,
        walk: &mut Walk,
        request: DepRequest,
        path: &mut Vec<String>,
    ) -> Result<(), ResolveError> {
        validate_package_name(&request.name)?;

        let request = self.bind_workspace_member(request, path)?;
        if let Some(search) = &mut walk.search {
            search
                .requesters
                .entry(request.name.clone())
                .or_default()
                .insert(path.last().cloned(), request.requirement.clone());
        }
        walk.states
            .entry(request.name.clone())
            .or_default()
            .add(&request)?;
        if let Some(index) = path.iter().position(|node| node == &request.name) {
            let mut cycle = path[index..].to_vec();
            cycle.push(request.name);
            return Err(ResolveError::CircularDependency { cycle });
        }
        if let Some(version) = walk.selected.get(&request.name) {
            if let (Some(search), Some(version)) = (&mut walk.search, version) {
                self.check_decision(search, &request, version, path.last())?;
            }
            return Ok(());
        }
        walk.selected.insert(request.name.clone(), None);

        let mut state = walk
            .previous
            .get(&request.name)
            .cloned()
            .unwrap_or_default();
        if walk.search.is_none() {
            // The versions that met this source may be gone in this walk.
            state.source = None;
        }
        state.add(&request)?;
        let Some(version) = self.select_version(walk, &request, &state, path)? else {
            return Ok(());
        };
        walk.selected
            .insert(request.name.clone(), Some(version.clone()));

        let registry_sources = self.registry_sources;
        let cached = self.load_manifest(&request.name, &version, &request.source)?;
        if let Some(search) = &mut walk.search {
            if cached
                .manifest
                .dependencies
                .values()
                .any(dependency_is_optional)
            {
                search.with_features.insert(request.name.clone());
            }
        }
        let dependencies = dependency_requests_from_manifest(
            &cached.manifest,
            &state,
            &cached.root,
            &request.source,
            registry_sources,
        )?;

        path.push(request.name);
        let visited = self.visit_all(walk, dependencies, path);
        path.pop();
        visited
    }

    /// Check a request that resolved to a workspace member against the
    /// member's version, and record the member's lockfile path.
    fn bind_workspace_member(
        &self,
        mut request: DepRequest,
        path: &[String],
    ) -> Result<DepRequest, ResolveError> {
        if let Some(member) = self.registry_sources.workspace_member(&request.name) {
            if request.source == PackageSource::Path(member.dir.clone()) {
                let requester = path.last().map_or(self.root_name, String::as_str);
                crate::workspace::member_satisfies(
                    requester,
                    &request.name,
                    &request.requirement,
                    &member.version,
                )
                .map_err(ResolveError::WorkspaceRequirement)?;
                request
                    .direct_path
                    .get_or_insert_with(|| workspace_lock_path(self.root, &member.dir));
            }
        }
        Ok(request)
    }

    fn select_version(
        &mut self,
        walk: &mut Walk,
        request: &DepRequest,
        state: &PackageState,
        path: &[String],
    ) -> Result<Option<String>, ResolveError> {
        if let PackageSource::Path(path) = &request.source {
            return self
                .load_path_manifest(&request.name, path, &state.requirement_list())
                .map(Some);
        }
        let Some(search) = &mut walk.search else {
            return self.highest_version(&request.name, state);
        };
        let decided = search.decision(&request.name).map(|d| d.version.clone());
        let Some(version) = decided else {
            return self.decide(search, &request.name, state);
        };
        self.check_decision(search, request, &version, path.last())?;
        Ok(search.conflict.is_none().then_some(version))
    }

    /// Note a conflict if `request` does not admit the version decided on.
    fn check_decision(
        &mut self,
        search: &mut Search,
        request: &DepRequest,
        version: &str,
        requester: Option<&String>,
    ) -> Result<(), ResolveError> {
        let version = semver::Version::parse(version).expect("a chosen version parses");
        if matches!(request.source, PackageSource::Path(_))
            || VersionReq::parse(&request.requirement)?.matches(&version)
        {
            return Ok(());
        }
        let mut state = PackageState::default();
        state.add(request)?;
        let asked = search.requesters[&request.name].values();
        state.requirements = asked.cloned().collect();
        self.note_conflict(search, &request.name, &state)?;
        let mut conflict = search.decided(requester);
        conflict.insert(request.name.clone());
        search.conflict = Some(conflict);
        Ok(())
    }

    /// The version to keep, or else the highest one that `state` and the
    /// compiler admit.
    fn highest_version(
        &mut self,
        package: &str,
        state: &PackageState,
    ) -> Result<Option<String>, ResolveError> {
        let source = state
            .source
            .clone()
            .expect("a visited package has a source");
        let candidates = self.candidates(package, state)?;
        let kept = self.registry_sources.kept(state.registry(), package);
        if let Some(kept) = candidates
            .iter()
            .find(|offered| Some(&offered.version) == kept)
        {
            let range = self.compiler_range(package, kept, &source)?;
            if compiler_admits(range.as_deref()) {
                return Ok(Some(kept.version.to_string()));
            }
        }
        let highest = best_compatible(
            package,
            &state.requirement_list(),
            candidates
                .into_iter()
                .map(|offered| (offered.version.clone(), offered)),
            |_, offered| self.compiler_range(package, offered, &source),
        )?;
        Ok(highest.map(|(version, _)| version.to_string()))
    }

    /// The error if a higher version than one of the answer's was made for an
    /// earlier compiler, which [`best_compatible`] refuses too.
    fn outdated(
        &mut self,
        search: &Search,
        walk: &Walk,
    ) -> Result<Option<ResolveError>, ResolveError> {
        for Decision {
            package, version, ..
        } in &search.decisions
        {
            let Some(state) = walk.states.get(package) else {
                continue;
            };
            let version = semver::Version::parse(version).expect("a chosen version parses");
            if self.registry_sources.kept(state.registry(), package) == Some(&version) {
                continue;
            }
            let source = state
                .source
                .clone()
                .expect("a visited package has a source");
            for offered in self.candidates(package, state)? {
                if offered.version <= version {
                    break;
                }
                let range = match self.compiler_range(package, &offered, &source) {
                    Err(error) if error.is_about_a_copy() => return Err(error),
                    range => range.ok().flatten(),
                };
                if let Some(range) = range.filter(|range| hew_compile::compiler_is_past(range)) {
                    return Ok(Some(ResolveError::CompilerRange {
                        package: package.clone(),
                        requirements: state.requirement_list(),
                        excluded: vec![(offered.version.to_string(), range)],
                    }));
                }
            }
        }
        Ok(None)
    }

    /// The versions that `state` admits, from the highest down.
    fn candidates(
        &mut self,
        package: &str,
        state: &PackageState,
    ) -> Result<Vec<OfferedVersion>, ResolveError> {
        let requirements = parse_requirements(&state.requirement_list())?;
        let mut versions = self.packages.versions(
            state.registry(),
            state.registry_selector.as_deref(),
            package,
        )?;
        versions.retain(|offered| requirements.iter().all(|req| req.matches(&offered.version)));
        versions.sort_by(|a, b| b.version.cmp(&a.version));
        Ok(versions)
    }

    /// The compiler range of a version, from its manifest unless the registry
    /// told it.
    fn compiler_range(
        &mut self,
        package: &str,
        offered: &OfferedVersion,
        source: &PackageSource,
    ) -> Result<Option<String>, ResolveError> {
        if let Some(range) = &offered.hew {
            return Ok(Some(range.clone()));
        }
        let cached = self.load_manifest(package, &offered.version.to_string(), source)?;
        Ok(cached.manifest.package.hew.clone())
    }

    fn load_manifest(
        &mut self,
        package: &str,
        version: &str,
        source: &PackageSource,
    ) -> Result<&CachedManifest, ResolveError> {
        let key = (source.clone(), package.to_string(), version.to_string());
        if !self.manifest_cache.contains_key(&key) {
            match source {
                PackageSource::Registry { registry } | PackageSource::Local { registry } => {
                    let root = self.packages.directory(registry, package, version)?;
                    let manifest =
                        manifest::parse_manifest(&root.join("hew.toml")).map_err(|source| {
                            ResolveError::ManifestRead {
                                package: package.to_string(),
                                version: version.to_string(),
                                source,
                            }
                        })?;
                    validate_registry_manifest(package, &manifest)?;
                    self.manifest_cache
                        .insert(key.clone(), CachedManifest { manifest, root });
                }
                PackageSource::Path(path) => {
                    self.load_path_manifest(package, path, &[version.to_string()])?;
                }
            }
        }
        Ok(self
            .manifest_cache
            .get(&key)
            .expect("manifest cache entry must exist after insertion"))
    }

    fn load_path_manifest(
        &mut self,
        package: &str,
        path: &Path,
        requirements: &[String],
    ) -> Result<String, ResolveError> {
        if !path.is_dir() {
            return Err(ResolveError::PathDependencyNotFound {
                package: package.to_string(),
                path: path.to_path_buf(),
            });
        }
        let manifest = manifest::parse_manifest(&path.join("hew.toml")).map_err(|source| {
            ResolveError::PathManifestRead {
                package: package.to_string(),
                path: path.to_path_buf(),
                source,
            }
        })?;
        if manifest.package.name != package {
            return Err(ResolveError::PathPackageNameMismatch {
                package: package.to_string(),
                declared: manifest.package.name,
                path: path.to_path_buf(),
            });
        }
        let version = semver::Version::parse(&manifest.package.version).map_err(|source| {
            ResolveError::InvalidVersionReq {
                input: manifest.package.version.clone(),
                source,
            }
        })?;
        if best_compatible(
            package,
            requirements,
            std::iter::once((version.clone(), ())),
            |_, ()| Ok(manifest.package.hew.clone()),
        )?
        .is_none()
        {
            return Err(ResolveError::PathVersionMismatch {
                package: package.to_string(),
                version: version.to_string(),
                requirements: requirements.to_vec(),
                path: path.to_path_buf(),
            });
        }
        let version = version.to_string();
        self.manifest_cache.insert(
            (
                PackageSource::Path(path.to_path_buf()),
                package.to_string(),
                version.clone(),
            ),
            CachedManifest {
                manifest,
                root: path.to_path_buf(),
            },
        );
        Ok(version)
    }
}

impl PackageState {
    fn add(&mut self, request: &DepRequest) -> Result<(), ResolveError> {
        match &self.source {
            Some(source) if source != &request.source => {
                return Err(ResolveError::ConflictingSources {
                    package: request.name.clone(),
                    first: source.clone(),
                    second: request.source.clone(),
                });
            }
            Some(_) => {}
            None => self.source = Some(request.source.clone()),
        }
        self.requirements.insert(request.requirement.clone());
        for (field, value) in [
            (&mut self.direct_requirement, &request.direct_requirement),
            (&mut self.registry_selector, &request.registry_selector),
            (&mut self.direct_path, &request.direct_path),
        ] {
            if field.is_none() {
                field.clone_from(value);
            }
        }
        self.requested_features
            .extend(request.features.iter().cloned());
        self.use_default_features |= request.use_default_features;
        Ok(())
    }

    fn requirement_list(&self) -> Vec<String> {
        self.requirements.iter().cloned().collect()
    }

    fn release(&self, package: &str, version: String) -> (String, String, String) {
        (self.registry().to_owned(), package.to_owned(), version)
    }

    /// The registry of a package that does not come from a path.
    fn registry(&self) -> &str {
        match &self.source {
            Some(PackageSource::Registry { registry } | PackageSource::Local { registry }) => {
                registry
            }
            source => unreachable!("{source:?} is not a registry"),
        }
    }

    fn unresolved(&self, package: &str) -> UnresolvedDep {
        UnresolvedDep {
            package: package.to_owned(),
            requirements: self.requirement_list(),
            registry: self.registry().to_owned(),
            registry_selector: self.registry_selector.clone(),
        }
    }
}

impl Search {
    fn decision(&self, package: &str) -> Option<&Decision> {
        let mut decisions = self.decisions.iter();
        decisions.find(|decision| decision.package == package)
    }

    /// The decisions that make `requester` ask for what it asks: its own, and
    /// those of its requesters if there is none or features have a part in it.
    fn decided(&self, requester: Option<&String>) -> Conflict {
        let mut conflict = Conflict::new();
        let mut seen = BTreeSet::new();
        let mut pending = vec![requester];
        while let Some(requester) = pending.pop() {
            let Some(package) = requester else {
                continue;
            };
            if !seen.insert(package) {
                continue;
            }
            let decided = self.decision(package).is_some();
            if decided {
                conflict.insert(package.clone());
            }
            if !decided || self.with_features.contains(package) {
                let requesters = self.requesters.get(package);
                pending.extend(
                    requesters
                        .into_iter()
                        .flat_map(BTreeMap::keys)
                        .map(Option::as_ref),
                );
            }
        }
        conflict
    }
}

impl Walk {
    fn met_conflict(&self) -> bool {
        let search = self.search.as_ref();
        search.is_some_and(|search| search.conflict.is_some())
    }

    fn finish(mut self) -> Result<Resolved, ResolveError> {
        if let Some(error) = self.error {
            return Err(error);
        }
        let mut resolved = Resolved::new();
        let mut failures = Vec::new();
        for (package, version) in self.selected {
            let state = self
                .states
                .remove(&package)
                .expect("a visited package has a state");
            let Some(version) = version else {
                failures.push(state.unresolved(&package));
                continue;
            };
            resolved.insert(
                package,
                ResolvedPackage {
                    version,
                    requirements: state.requirements.into_iter().collect(),
                    direct_requirement: state.direct_requirement,
                    source: state.source.expect("a visited package has a source"),
                    direct_path: state.direct_path,
                },
            );
        }
        if failures.is_empty() {
            Ok(resolved)
        } else {
            Err(ResolveError::UnresolvableDeps { failures })
        }
    }
}

/// Pad a version string to three dot-separated parts.
///
/// `"1"` → `"1.0.0"`, `"1.0"` → `"1.0.0"`, `"1.0.0"` unchanged.
fn normalize_version(v: &str) -> String {
    let dot_count = v.chars().filter(|&c| c == '.').count();
    match dot_count {
        0 => format!("{v}.0.0"),
        1 => format!("{v}.0"),
        _ => v.to_string(),
    }
}

fn available_versions(
    registry: &Registry,
    sources: &RegistrySources,
    confirmed_versions: Option<&BTreeMap<(String, String), BTreeSet<String>>>,
) -> BTreeMap<(String, String), Vec<semver::Version>> {
    let mut versions = BTreeMap::<(String, String), Vec<semver::Version>>::new();
    let mut identities = sources.named.values().cloned().collect::<BTreeSet<_>>();
    identities.insert(sources.default_registry.clone());
    for identity in identities {
        for package in registry.list_packages_for(&identity) {
            let package_key = (identity.clone(), package.name.clone());
            if confirmed_versions.is_some_and(|confirmed| {
                !confirmed
                    .get(&package_key)
                    .is_some_and(|versions| versions.contains(&package.version))
            }) {
                continue;
            }
            if let Ok(version) = semver::Version::parse(&package.version) {
                versions.entry(package_key).or_default().push(version);
            }
        }
    }
    for package_versions in versions.values_mut() {
        package_versions.sort();
        package_versions.dedup();
    }
    versions
}

fn parse_requirements(requirements: &[String]) -> Result<Vec<VersionReq>, ResolveError> {
    requirements
        .iter()
        .map(|requirement| VersionReq::parse(requirement))
        .collect()
}

/// Whether this compiler is in `range`. A range that does not parse admits none.
fn compiler_admits(range: Option<&str>) -> bool {
    range.is_none_or(|range| hew_compile::compiler_supports(range).unwrap_or(false))
}

// All version sets, including a one-version lock, use the same ordering
// and the same interpretation of the package's compiler requirement.
fn best_compatible<T>(
    package: &str,
    requirements: &[String],
    candidates: impl Iterator<Item = (semver::Version, T)>,
    mut compiler_range: impl FnMut(&semver::Version, &T) -> Result<Option<String>, ResolveError>,
) -> Result<Option<(semver::Version, T)>, ResolveError> {
    let reqs = parse_requirements(requirements)?;
    let mut candidates: Vec<_> = candidates
        .filter(|(v, _)| reqs.iter().all(|req| req.matches(v)))
        .collect();
    candidates.sort_by(|(a, _), (b, _)| a.cmp(b));
    let mut excluded = Vec::new();
    for (version, candidate) in candidates.into_iter().rev() {
        if let Some(range) = compiler_range(&version, &candidate)? {
            if !compiler_admits(Some(&range)) {
                // A package that stopped before this compiler did not start
                // supporting it earlier: an older version without a limit
                // would only fail inside its own code.
                let past = hew_compile::compiler_is_past(&range);
                excluded.push((version.to_string(), range));
                if past {
                    break;
                }
                continue;
            }
        }
        return Ok(Some((version, candidate)));
    }
    if excluded.is_empty() {
        Ok(None)
    } else {
        Err(ResolveError::CompilerRange {
            package: package.to_owned(),
            requirements: requirements.to_vec(),
            excluded,
        })
    }
}

fn root_requests(
    manifest: &HewManifest,
    root: &Path,
    sources: &RegistrySources,
) -> Result<Vec<DepRequest>, ResolveError> {
    manifest
        .dependencies
        .iter()
        .map(|(name, dep_spec)| {
            let (source, registry_selector) =
                dependency_source(name, dep_spec, root, None, sources, None)?;
            Ok(DepRequest {
                name: name.clone(),
                requirement: dep_spec.version_req().to_string(),
                direct_requirement: Some(dep_spec.version_req().to_string()),
                features: requested_features(dep_spec),
                use_default_features: uses_default_features(dep_spec),
                registry_selector,
                source,
                direct_path: dependency_path(dep_spec).map(ToString::to_string),
            })
        })
        .collect()
}

fn dependency_path(dep_spec: &DepSpec) -> Option<&str> {
    match dep_spec {
        DepSpec::Version(_) => None,
        DepSpec::Table(table) => table.path.as_deref(),
    }
}

fn dependency_source(
    package: &str,
    dep_spec: &DepSpec,
    root: &Path,
    inherited: Option<(&str, Option<&str>)>,
    sources: &RegistrySources,
    registry_origin: Option<&str>,
) -> Result<(PackageSource, Option<String>), ResolveError> {
    let path = dependency_path(dep_spec);
    let selector = dependency_registry(dep_spec);
    if let Some(parent) = registry_origin {
        if let Some(path) = path {
            return Err(ResolveError::RegistryPathDependency {
                package: parent.to_string(),
                dependency: package.to_string(),
                path: path.to_string(),
            });
        }
    }
    if path.is_some() && selector.is_some() {
        return Err(ResolveError::PathAndRegistry {
            package: package.to_string(),
        });
    }
    if let Some(path) = sources.root_paths.get(package) {
        return Ok((PackageSource::Path(path.clone()), None));
    }
    let Some(path) = path else {
        if selector.is_none() {
            if let Some(member) = sources.workspace_member(package) {
                return Ok((PackageSource::Path(member.dir.clone()), None));
            }
        }
        let (registry, registry_selector) = sources.resolve(selector.as_deref(), inherited)?;
        return Ok((PackageSource::Registry { registry }, registry_selector));
    };
    Ok((
        PackageSource::Path(local_directory(package, root, path)?),
        None,
    ))
}

/// The directory of the local package that a manifest in `root` finds at
/// `path`.
fn local_directory(package: &str, root: &Path, path: &str) -> Result<PathBuf, ResolveError> {
    let directory = root.join(path);
    directory
        .canonicalize()
        .ok()
        .filter(|directory| directory.is_dir())
        .ok_or_else(|| ResolveError::PathDependencyNotFound {
            package: package.to_string(),
            path: directory,
        })
}

fn requested_features(dep_spec: &DepSpec) -> BTreeSet<String> {
    match dep_spec {
        DepSpec::Version(_) => BTreeSet::new(),
        DepSpec::Table(table) => table
            .features
            .clone()
            .unwrap_or_default()
            .into_iter()
            .collect(),
    }
}

fn uses_default_features(dep_spec: &DepSpec) -> bool {
    match dep_spec {
        DepSpec::Version(_) => true,
        DepSpec::Table(table) => table.default_features.unwrap_or(true),
    }
}

fn dependency_registry(dep_spec: &DepSpec) -> Option<String> {
    match dep_spec {
        DepSpec::Version(_) => None,
        DepSpec::Table(table) => table.registry.clone(),
    }
}

fn dependency_requests_from_manifest(
    manifest: &HewManifest,
    state: &PackageState,
    root: &Path,
    parent_source: &PackageSource,
    sources: &RegistrySources,
) -> Result<Vec<DepRequest>, ResolveError> {
    if matches!(
        parent_source,
        PackageSource::Registry { .. } | PackageSource::Local { .. }
    ) {
        validate_registry_manifest(&manifest.package.name, manifest)?;
    }
    let active_features = resolve_active_features(manifest, state);
    // A local package keeps the members of its own workspace.
    let own_workspace = match parent_source {
        PackageSource::Path(directory) => crate::workspace::find_enclosing(directory)
            .map_err(ResolveError::WorkspaceRequirement)?,
        PackageSource::Registry { .. } | PackageSource::Local { .. } => None,
    };
    let mut requests = Vec::new();
    for (name, dep_spec) in &manifest.dependencies {
        if dependency_is_optional(dep_spec)
            && !active_features.enabled_optional_dependencies.contains(name)
        {
            continue;
        }

        let inherited = match parent_source {
            PackageSource::Registry { registry } | PackageSource::Local { registry } => {
                Some((registry.as_str(), state.registry_selector.as_deref()))
            }
            PackageSource::Path(_) => None,
        };
        let (source, registry_selector) = dependency_source(
            name,
            dep_spec,
            root,
            inherited,
            sources,
            matches!(
                parent_source,
                PackageSource::Registry { .. } | PackageSource::Local { .. }
            )
            .then_some(manifest.package.name.as_str()),
        )?;
        let (source, registry_selector) = match own_workspace
            .as_ref()
            .filter(|_| !crate::workspace::is_explicit_source(dep_spec))
            .and_then(|workspace| workspace.member(name))
        {
            Some(member) if matches!(source, PackageSource::Registry { .. }) => {
                (PackageSource::Path(member.dir.clone()), None)
            }
            _ => (source, registry_selector),
        };
        requests.push(DepRequest {
            name: name.clone(),
            requirement: dep_spec.version_req().to_string(),
            direct_requirement: None,
            features: requested_features(dep_spec),
            use_default_features: uses_default_features(dep_spec),
            registry_selector,
            source,
            direct_path: None,
        });
    }

    Ok(requests)
}

/// Reject path dependencies in a manifest obtained from a registry.
///
/// This checks normal and development dependencies so cached or downloaded
/// registry content cannot smuggle any local filesystem dependency.
pub(crate) fn validate_registry_manifest(
    package: &str,
    manifest: &HewManifest,
) -> Result<(), ResolveError> {
    for (dependency, spec) in manifest
        .dependencies
        .iter()
        .chain(manifest.dev_dependencies.iter())
    {
        if let Some(path) = dependency_path(spec) {
            return Err(ResolveError::RegistryPathDependency {
                package: package.to_string(),
                dependency: dependency.clone(),
                path: path.to_string(),
            });
        }
    }
    Ok(())
}

fn dependency_is_optional(dep_spec: &DepSpec) -> bool {
    matches!(dep_spec, DepSpec::Table(table) if table.optional.unwrap_or(false))
}

fn resolve_active_features(manifest: &HewManifest, state: &PackageState) -> ActiveFeatures {
    let mut pending: Vec<String> = state.requested_features.iter().cloned().collect();
    if state.use_default_features {
        pending.extend(
            manifest
                .features
                .get("default")
                .cloned()
                .unwrap_or_default(),
        );
    }

    let mut seen_features = BTreeSet::new();
    let mut active = ActiveFeatures::default();

    while let Some(feature) = pending.pop() {
        if manifest.dependencies.contains_key(&feature) {
            active.enabled_optional_dependencies.insert(feature.clone());
        }

        if !seen_features.insert(feature.clone()) {
            continue;
        }

        if let Some(implied) = manifest.features.get(&feature) {
            for item in implied {
                if manifest.dependencies.contains_key(item) {
                    active.enabled_optional_dependencies.insert(item.clone());
                } else {
                    pending.push(item.clone());
                }
            }
        }
    }

    active
}

/// Find the highest installed version of `package_name` matching `requirement`.
///
/// Scans the registry for all installed versions of the named package, filters
/// them against the parsed requirement, and returns the highest match.
///
/// # Errors
///
/// Returns [`ResolveError::InvalidVersionReq`] if `requirement` cannot be
/// parsed, or [`ResolveError::NoMatchingVersion`] if no installed version
/// satisfies the requirement.
pub fn resolve_version(
    package_name: &str,
    requirement: &str,
    registry: &Registry,
) -> Result<String, ResolveError> {
    resolve_cached_version(package_name, &[requirement.to_owned()], registry)?.ok_or_else(|| {
        ResolveError::NoMatchingVersion {
            package: package_name.to_string(),
            requirement: requirement.to_string(),
        }
    })
}

/// Resolve one direct dependency from the manifest that declares it.
///
/// Registry dependencies are selected from the installed package registry.
/// Path dependencies are resolved relative to `root` and validated against
/// their local manifest.
///
/// # Errors
///
/// Returns [`ResolveError`] when the dependency requirement is invalid, no
/// registry version matches, or a path dependency is missing or malformed.
pub fn resolve_dependency_from_root(
    root_name: &str,
    package_name: &str,
    spec: &DepSpec,
    root: &Path,
    registry: &Registry,
    sources: &RegistrySources,
) -> Result<String, ResolveError> {
    validate_package_name(package_name)?;
    let (source, _) = dependency_source(package_name, spec, root, None, sources, None)?;
    match source {
        PackageSource::Registry { .. } | PackageSource::Local { .. } => {
            resolve_version(package_name, spec.version_req(), registry)
        }
        PackageSource::Path(path) => {
            if let Some(member) = sources.workspace_member(package_name) {
                crate::workspace::member_satisfies(
                    root_name,
                    package_name,
                    spec.version_req(),
                    &member.version,
                )
                .map_err(ResolveError::WorkspaceRequirement)?;
            }
            let mut packages = Installed::cached(registry, sources, None);
            let mut resolver = Resolver::new(&mut packages, sources, root, root_name);
            resolver.load_path_manifest(package_name, &path, &[spec.version_req().to_string()])
        }
    }
}

/// The path a lockfile in `project_root` records for the local package at
/// `member_dir`: relative and `/`-separated, so the lockfile does not depend
/// on where the checkout lives. A package on another Windows drive has no
/// relative path and keeps its absolute one.
#[must_use]
pub fn workspace_lock_path(project_root: &Path, member_dir: &Path) -> String {
    let from = project_root
        .canonicalize()
        .unwrap_or_else(|_| project_root.to_path_buf());
    let from: Vec<_> = from.components().collect();
    let to: Vec<_> = member_dir.components().collect();
    let common = from
        .iter()
        .zip(&to)
        .take_while(|(left, right)| left == right)
        .count();
    if common == 0 {
        return hew_compile::portable_path(member_dir);
    }
    let mut parts: Vec<String> = vec!["..".to_string(); from.len() - common];
    parts.extend(
        to[common..]
            .iter()
            .map(|part| part.as_os_str().to_string_lossy().into_owned()),
    );
    if parts.is_empty() {
        ".".to_string()
    } else {
        parts.join("/")
    }
}

/// Find the highest cached version satisfying all active requirements.
///
/// # Errors
///
/// Returns [`ResolveError::InvalidVersionReq`] if any requirement is invalid.
pub fn resolve_cached_version(
    package_name: &str,
    requirements: &[String],
    registry: &Registry,
) -> Result<Option<String>, ResolveError> {
    validate_package_name(package_name)?;
    let sources = RegistrySources::default_source();
    let state = PackageState {
        requirements: requirements.iter().cloned().collect(),
        source: Some(PackageSource::Registry {
            registry: sources.default_registry().to_owned(),
        }),
        ..PackageState::default()
    };
    let mut packages = Installed::cached(registry, &sources, None);
    Resolver::new(&mut packages, &sources, Path::new("."), "").highest_version(package_name, &state)
}

fn validate_package_name(package: &str) -> Result<(), ResolveError> {
    if package_name::is_valid(package) {
        Ok(())
    } else {
        Err(ResolveError::InvalidPackageName {
            package: package.to_string(),
        })
    }
}

/// Resolved version from a remote index query.
#[derive(Debug)]
pub struct ResolvedEntry {
    /// Exact package identity retained from the checked registry response.
    pub registry_name: String,
    pub version: String,
    pub checksum: String,
    pub dl: Option<String>,
    /// Ed25519 signature of the checksum, or empty when a proof holds the signature.
    pub sig: String,
    /// Fingerprint of the signing key.
    pub key_fp: String,
    /// Registry counter-signature.
    pub registry_sig: Option<String>,
    /// Fingerprint or key ID of the registry signing key.
    pub registry_key_fp: Option<String>,
    /// Timestamp when the registry accepted the publish.
    pub published_at: Option<String>,
}

/// The highest non-yanked entry matching every requirement whose compiler
/// range admits the running compiler, unless a higher one was made for an
/// earlier compiler. An entry whose `hew` range does not parse is skipped: its
/// compatibility cannot be confirmed.
fn best_matching_entry<'a>(
    entries: &'a [IndexEntry],
    requirements: &[String],
) -> Result<Option<(semver::Version, &'a IndexEntry)>, ResolveError> {
    let candidates = entries
        .iter()
        .filter(|entry| !entry.yanked.is_yanked())
        .filter_map(|entry| semver::Version::parse(&entry.vers).ok().map(|v| (v, entry)));
    best_compatible(
        entries.first().map_or("", |entry| entry.name.as_str()),
        requirements,
        candidates,
        |_, entry| Ok(entry.hew.clone()),
    )
}

/// Find the highest non-yanked version from remote index entries that matches
/// a version requirement.
///
/// # Errors
///
/// Returns [`ResolveError::InvalidVersionReq`] if `requirement` cannot be parsed.
#[allow(
    dead_code,
    reason = "public API reserved for single-requirement callers"
)]
pub fn resolve_version_from_entries(
    entries: &[IndexEntry],
    requirement: &str,
) -> Result<Option<ResolvedEntry>, ResolveError> {
    resolve_version_from_entries_with_requirements(entries, &[requirement.to_string()])
}

/// Find the highest non-yanked version from remote index entries that satisfies
/// every version requirement in `requirements`.
///
/// # Errors
///
/// Returns [`ResolveError::InvalidVersionReq`] if any requirement cannot be parsed.
pub fn resolve_version_from_entries_with_requirements(
    entries: &[IndexEntry],
    requirements: &[String],
) -> Result<Option<ResolvedEntry>, ResolveError> {
    Ok(best_matching_entry(entries, requirements)?
        .map(|(version, entry)| resolved_entry(version.to_string(), entry)))
}

/// The entry for exactly `version`, as a lock pins it: a yanked version stays
/// available to the locks that already name it.
#[must_use]
pub fn entry_for_version(entries: &[IndexEntry], version: &str) -> Option<ResolvedEntry> {
    entries
        .iter()
        .find(|entry| entry.vers == version)
        .map(|entry| resolved_entry(version.to_string(), entry))
}

fn resolved_entry(version: String, entry: &IndexEntry) -> ResolvedEntry {
    ResolvedEntry {
        registry_name: entry
            .registry_name
            .clone()
            .unwrap_or_else(|| entry.name.clone()),
        version,
        checksum: entry.cksum.clone(),
        dl: entry.dl.clone(),
        sig: entry.sig.clone(),
        key_fp: entry.key_fp.clone(),
        registry_sig: entry.registry_sig.clone(),
        registry_key_fp: entry.registry_key_fp.clone(),
        published_at: entry.published_at.clone(),
    }
}

/// Resolve every dependency in `manifest` to exact installed versions,
/// traversing the full transitive dependency graph.
///
/// Resolution is greedy: for each package, the resolver picks the highest locally
/// installed version compatible with every requirement currently imposed on that
/// package. Feature requests are unified across the graph.
///
/// # Errors
///
/// Returns [`ResolveError::InvalidVersionReq`] if any requirement string is
/// unparseable, [`ResolveError::CircularDependency`] when the resolved graph
/// contains a cycle, [`ResolveError::ManifestRead`] when an installed package
/// manifest cannot be read, or [`ResolveError::UnresolvableDeps`] listing every
/// package that still needs a locally available compatible version.
pub fn resolve_all(
    manifest: &HewManifest,
    registry: &Registry,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    resolve_all_from_root(manifest, Path::new("."), registry)
}

/// Resolve dependencies from the cache, interpreting path dependencies
/// relative to `root`.
///
/// # Errors
///
/// Returns [`ResolveError`] when the graph cannot be resolved.
pub fn resolve_all_from_root(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    let sources = RegistrySources::default_source();
    resolve_all_inner(manifest, root, registry, &sources, None, None)
}

/// Resolve from the cache slots of the given registry sources.
///
/// # Errors
///
/// Returns [`ResolveError`] when the source-bound graph cannot be resolved.
pub fn resolve_all_from_root_with_sources(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    sources: &RegistrySources,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    resolve_all_inner(manifest, root, registry, sources, None, None)
}

/// Resolve dependencies using only registry versions confirmed by the current
/// online install operation. Path dependencies remain available from disk.
///
/// # Errors
///
/// Returns [`ResolveError`] when the graph cannot be resolved.
pub fn resolve_all_confirmed(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    confirmed_versions: &BTreeMap<(String, String), BTreeSet<String>>,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    let sources = RegistrySources::default_source();
    resolve_all_inner(
        manifest,
        root,
        registry,
        &sources,
        Some(confirmed_versions),
        None,
    )
}

/// Resolve a dependency graph using the exact registry versions recorded in a
/// lockfile. Path dependencies continue to be resolved from their declared
/// paths, but no registry version outside `pinned_registry_paths` is eligible.
///
/// # Errors
///
/// Returns [`ResolveError`] when an exact locked version is missing,
/// incompatible with the graph, or otherwise cannot be resolved.
pub fn resolve_all_locked(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    pinned_registry_paths: &BTreeMap<(String, String, String), PathBuf>,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    resolve_all_pinned(manifest, root, registry, pinned_registry_paths)
}

/// Resolve dependencies using only the exact immutable registry generations
/// verified by the current install operation. Path dependencies remain
/// available from disk.
///
/// # Errors
///
/// Returns [`ResolveError`] when the pinned graph cannot satisfy all dependency
/// requirements or a pinned manifest cannot be loaded.
pub fn resolve_all_pinned(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    pinned_registry_paths: &BTreeMap<(String, String, String), PathBuf>,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    let sources = RegistrySources::default_source();
    resolve_all_inner(
        manifest,
        root,
        registry,
        &sources,
        None,
        Some(pinned_registry_paths),
    )
}

/// Resolve using exact source-bound immutable registry generations.
///
/// # Errors
///
/// Returns [`ResolveError`] when the pinned source-bound graph cannot be
/// resolved.
pub fn resolve_all_pinned_with_sources(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    sources: &RegistrySources,
    pinned_registry_paths: &BTreeMap<(String, String, String), PathBuf>,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    resolve_all_inner(
        manifest,
        root,
        registry,
        sources,
        None,
        Some(pinned_registry_paths),
    )
}

fn resolve_all_inner(
    manifest: &HewManifest,
    root: &Path,
    registry: &Registry,
    registry_sources: &RegistrySources,
    confirmed_versions: Option<&BTreeMap<(String, String), BTreeSet<String>>>,
    pinned_registry_paths: Option<&BTreeMap<(String, String, String), PathBuf>>,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    let mut packages = match pinned_registry_paths {
        Some(paths) => Installed::pinned(registry, paths),
        None => Installed::cached(registry, registry_sources, confirmed_versions),
    };
    resolve_from(manifest, root, registry_sources, &mut packages)
}

/// Resolve a dependency graph with the versions that `packages` offers.
pub(crate) fn resolve_from(
    manifest: &HewManifest,
    root: &Path,
    sources: &RegistrySources,
    packages: &mut dyn Packages,
) -> Result<BTreeMap<String, ResolvedPackage>, ResolveError> {
    let sources = sources.with_root_paths(manifest, root)?;
    Resolver::new(packages, &sources, root, &manifest.package.name).resolve(manifest)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::manifest::{DepTable, Package};

    mod graph_properties;

    #[derive(Clone, Copy)]
    struct FakeDep<'a> {
        name: &'a str,
        version: &'a str,
        optional: bool,
        features: &'a [&'a str],
        default_features: bool,
    }

    /// Create a temporary registry directory and `Registry` handle.
    ///
    /// The returned `TempDir` must be kept alive for the registry to remain
    /// valid.
    fn test_registry() -> (tempfile::TempDir, Registry) {
        let dir = tempfile::tempdir().unwrap();
        let reg = Registry::with_root(dir.path().to_path_buf());
        (dir, reg)
    }

    /// Install a fake package version in the registry.
    fn install_fake(registry: &Registry, name: &str, version: &str) {
        install_fake_package(registry, name, version, &[], &[]);
    }

    fn install_fake_package(
        registry: &Registry,
        name: &str,
        version: &str,
        dependencies: &[FakeDep<'_>],
        features: &[(&str, &[&str])],
    ) {
        use std::fmt::Write as _;

        let dir =
            registry.package_dir_for(&crate::config::default_registry_identity(), name, version);
        std::fs::create_dir_all(&dir).unwrap();

        let mut content = format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n");
        if !dependencies.is_empty() {
            content.push_str("\n[dependencies]\n");
            for dependency in dependencies {
                if !dependency.optional
                    && dependency.features.is_empty()
                    && dependency.default_features
                {
                    let _ = writeln!(
                        content,
                        "\"{}\" = \"{}\"",
                        dependency.name, dependency.version
                    );
                } else {
                    let _ = write!(
                        content,
                        "\"{}\" = {{ version = \"{}\"",
                        dependency.name, dependency.version
                    );
                    if dependency.optional {
                        content.push_str(", optional = true");
                    }
                    if !dependency.features.is_empty() {
                        let features = dependency
                            .features
                            .iter()
                            .map(|feature| format!("\"{feature}\""))
                            .collect::<Vec<_>>()
                            .join(", ");
                        let _ = write!(content, ", features = [{features}]");
                    }
                    if !dependency.default_features {
                        content.push_str(", default_features = false");
                    }
                    content.push_str(" }\n");
                }
            }
        }

        if !features.is_empty() {
            content.push_str("\n[features]\n");
            for (feature_name, enabled) in features {
                let enabled = enabled
                    .iter()
                    .map(|item| format!("\"{item}\""))
                    .collect::<Vec<_>>()
                    .join(", ");
                let _ = writeln!(content, "{feature_name} = [{enabled}]");
            }
        }

        std::fs::write(dir.join("hew.toml"), content).unwrap();
    }

    // ── VersionReq parsing ──────────────────────────────────────────────

    #[test]
    fn normalizes_hew_version_requirements() {
        for (input, canonical) in [
            ("2", "=2.0.0"),
            ("1.0", "=1.0.0"),
            ("1.2.3", "=1.2.3"),
            (" ~1.2 ", "~1.2.0"),
        ] {
            assert_eq!(
                VersionReq::parse(input).unwrap().inner,
                semver::VersionReq::parse(canonical).unwrap(),
                "{input}"
            );
        }
    }

    #[test]
    fn parse_invalid_version_is_error() {
        assert!(VersionReq::parse("not-a-version").is_err());
    }

    #[test]
    fn parse_empty_string_is_error() {
        assert!(VersionReq::parse("").is_err());
    }

    // ── resolve_version ─────────────────────────────────────────────────

    #[test]
    fn cached_versions_respect_compiler_ranges_before_selecting_the_highest() {
        let (_dir, registry) = test_registry();
        let id = crate::config::default_registry_identity();
        for (version, range) in [("1.9.0", ">=0.1"), ("1.10.0", ">=0.1"), ("1.11.0", ">=9.0")] {
            install_fake(&registry, "calc", version);
            let path = registry
                .package_dir_for(&id, "calc", version)
                .join("hew.toml");
            std::fs::write(
                path,
                format!("[package]\nname = \"calc\"\nversion = \"{version}\"\nhew = \"{range}\"\n"),
            )
            .unwrap();
        }
        assert_eq!(resolve_version("calc", "^1", &registry).unwrap(), "1.10.0");
        let error = resolve_cached_version("calc", &["=1.11.0".into()], &registry).unwrap_err();
        assert!(matches!(error, ResolveError::CompilerRange { .. }));
    }

    #[test]
    fn an_unreadable_version_to_keep_is_not_replaced() {
        let (_dir, registry) = test_registry();
        let id = crate::config::default_registry_identity();
        install_fake(&registry, "calc", "1.0.0");
        install_fake(&registry, "calc", "1.1.0");
        let mut sources = RegistrySources::default_source();
        let calc = (id.clone(), "calc".to_string());
        sources.kept.insert(calc, semver::Version::new(1, 0, 0));
        let any = DepSpec::Version("^1".to_string());
        let manifest = test_manifest(BTreeMap::from([("calc".to_string(), any)]));
        let resolve =
            || resolve_all_from_root_with_sources(&manifest, Path::new("."), &registry, &sources);
        assert_eq!(resolve().unwrap()["calc"].version, "1.0.0");

        let kept = registry.package_dir_for(&id, "calc", "1.0.0");
        std::fs::write(kept.join("hew.toml"), "damaged").unwrap();
        let error = resolve().unwrap_err();
        assert!(
            matches!(error, ResolveError::ManifestRead { .. }),
            "{error}"
        );
    }

    #[test]
    fn locked_version_uses_the_pinned_manifest_and_never_substitutes_a_cache_hit() {
        let (_dir, registry) = test_registry();
        let id = crate::config::default_registry_identity();
        install_fake(&registry, "calc", "1.0.0");
        install_fake(&registry, "calc", "1.1.0");
        let project = tempfile::tempdir().unwrap();
        let pinned = project.path().join("locked");
        std::fs::create_dir(&pinned).unwrap();
        std::fs::write(
            pinned.join("hew.toml"),
            "[package]\nname = \"calc\"\nversion = \"1.1.0\"\nhew = \">=9.0\"\n",
        )
        .unwrap();
        let paths = BTreeMap::from([((id, "calc".into(), "1.1.0".into()), pinned)]);
        let manifest = test_manifest(BTreeMap::from([(
            "calc".into(),
            DepSpec::Version("^1".into()),
        )]));
        let error = resolve_all_locked(&manifest, project.path(), &registry, &paths).unwrap_err();
        assert!(matches!(error, ResolveError::CompilerRange { .. }));
        assert!(error
            .to_string()
            .contains("calc@1.1.0 requires hew `>=9.0`"));
    }

    #[test]
    fn resolve_no_matching_version() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.0.0");

        let err = resolve_version("mypkg", ">=2.0", &reg).unwrap_err();
        assert!(matches!(err, ResolveError::NoMatchingVersion { .. }));
    }

    #[test]
    fn resolve_version_rejects_traversal_package_name() {
        let (_dir, reg) = test_registry();

        let err = resolve_version("evil.../../../tmp/pwned", "1.0.0", &reg).unwrap_err();
        assert!(matches!(err, ResolveError::InvalidPackageName { .. }));
        assert!(err
            .to_string()
            .contains("invalid package name `evil.../../../tmp/pwned`"));
    }

    // ── resolve_all ─────────────────────────────────────────────────────

    fn test_manifest(deps: BTreeMap<String, manifest::DepSpec>) -> HewManifest {
        HewManifest {
            package: Package {
                name: "myapp".to_string(),
                version: "0.1.0".to_string(),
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
                edition: crate::manifest::default_edition(),
                hew: None,
                main: None,
            },
            dependencies: deps,
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        }
    }

    #[test]
    fn resolve_all_rejects_traversal_transitive_dependency_name() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "acme.innocent",
            "1.0.0",
            &[FakeDep {
                name: "evil.../../../tmp/pwned",
                version: "1.0.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );

        let manifest = test_manifest(BTreeMap::from([(
            "acme.innocent".to_string(),
            manifest::DepSpec::Version("1.0.0".to_string()),
        )]));

        let err = resolve_all(&manifest, &reg).unwrap_err();
        match err {
            ResolveError::InvalidPackageName { package } => {
                assert_eq!(package, "evil.../../../tmp/pwned");
            }
            other => panic!("expected InvalidPackageName, got: {other}"),
        }
    }

    /// 1.8.0 is chosen until `lowering.beta` is met, and its requirement must
    /// go when it does.
    #[test]
    fn a_version_no_longer_chosen_leaves_no_requirement_behind() {
        let dep = |name, version| FakeDep {
            name,
            version,
            optional: false,
            features: &[],
            default_features: true,
        };
        let (_dir, reg) = test_registry();
        let package =
            |name, version, deps: &[_]| install_fake_package(&reg, name, version, deps, &[]);
        package("lowering.alpha", "1.0.0", &[dep("lowering.shared", "^1.0")]);
        package(
            "lowering.beta",
            "1.0.0",
            &[dep("lowering.shared", "<=1.2.0")],
        );
        package("lowering.shared", "1.2.0", &[dep("lowering.zeta", "1.0.0")]);
        package("lowering.shared", "1.8.0", &[dep("lowering.zeta", "2.0.0")]);
        package("lowering.zeta", "1.0.0", &[]);
        package("lowering.zeta", "2.0.0", &[]);

        let any = || manifest::DepSpec::Version("*".to_string());
        let manifest = test_manifest(BTreeMap::from([
            ("lowering.alpha".to_string(), any()),
            ("lowering.beta".to_string(), any()),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["lowering.shared"].version, "1.2.0");
        assert_eq!(resolved["lowering.zeta"].version, "1.0.0");
        assert_eq!(resolved["lowering.zeta"].requirements, ["1.0.0"]);
    }

    /// Only a search settles these: choosing the highest version that the
    /// other package's last one admits goes round in circles.
    #[test]
    fn versions_that_lower_each_other_settle() {
        let (_dir, reg) = test_registry();
        let dep = |name| FakeDep {
            name,
            version: "<=1.0.0",
            optional: false,
            features: &[],
            default_features: true,
        };
        install_fake_package(&reg, "mutual.x", "1.0.0", &[dep("mutual.y")], &[]);
        install_fake(&reg, "mutual.x", "2.0.0");
        install_fake(&reg, "mutual.y", "1.0.0");
        install_fake_package(&reg, "mutual.y", "2.0.0", &[dep("mutual.x")], &[]);

        let any = || manifest::DepSpec::Version("*".to_string());
        let manifest = test_manifest(BTreeMap::from([
            ("mutual.x".to_string(), any()),
            ("mutual.y".to_string(), any()),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["mutual.x"].version, "2.0.0");
        assert_eq!(resolved["mutual.y"].version, "1.0.0");
    }

    #[test]
    fn resolve_all_detects_circular_dependencies() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "cycle.a",
            "1.0.0",
            &[FakeDep {
                name: "cycle.b",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "cycle.b",
            "1.0.0",
            &[FakeDep {
                name: "cycle.c",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "cycle.c",
            "1.0.0",
            &[FakeDep {
                name: "cycle.a",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );

        let manifest = test_manifest(BTreeMap::from([(
            "cycle.a".to_string(),
            manifest::DepSpec::Version("^1.0".to_string()),
        )]));

        let err = resolve_all(&manifest, &reg).unwrap_err();
        match err {
            ResolveError::CircularDependency { cycle } => {
                assert_eq!(
                    cycle,
                    vec![
                        "cycle.a".to_string(),
                        "cycle.b".to_string(),
                        "cycle.c".to_string(),
                        "cycle.a".to_string(),
                    ]
                );
            }
            other => panic!("expected CircularDependency, got: {other}"),
        }
    }

    #[test]
    fn an_optional_dependency_needs_a_feature_that_names_it() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "feature.tls", "1.1.0");
        install_fake_package(
            &reg,
            "feature.core",
            "1.0.0",
            &[FakeDep {
                name: "feature.tls",
                version: "^1.0",
                optional: true,
                features: &[],
                default_features: true,
            }],
            &[("default", &["tls"]), ("tls", &["feature.tls"])],
        );

        for (features, default_features, wanted) in [
            (vec!["tls".to_string()], false, true),
            (vec![], true, true),
            (vec![], false, false),
        ] {
            let manifest = test_manifest(BTreeMap::from([(
                "feature.core".to_string(),
                manifest::DepSpec::Table(DepTable {
                    version: "^1.0".to_string(),
                    optional: None,
                    features: Some(features),
                    default_features: Some(default_features),
                    registry: None,
                    path: None,
                }),
            )]));

            let resolved = resolve_all(&manifest, &reg).unwrap();
            assert_eq!(resolved.contains_key("feature.tls"), wanted);
        }
    }

    #[test]
    fn confirmed_resolution_refuses_unconfirmed_cached_version() {
        let (_dir, registry) = test_registry();
        install_fake(&registry, "cached.pkg", "1.0.0");
        let registry_id = crate::config::default_registry_identity();
        let manifest = test_manifest(BTreeMap::from([(
            "cached.pkg".to_string(),
            DepSpec::Version("1.0.0".to_string()),
        )]));
        let confirmed = BTreeMap::new();

        let error = resolve_all_confirmed(&manifest, Path::new("."), &registry, &confirmed)
            .expect_err("unconfirmed cache entry must be unavailable");
        assert!(matches!(error, ResolveError::UnresolvableDeps { .. }));

        let confirmed = BTreeMap::from([(
            (registry_id, "cached.pkg".to_string()),
            BTreeSet::from(["1.0.0".to_string()]),
        )]);
        let resolved = resolve_all_confirmed(&manifest, Path::new("."), &registry, &confirmed)
            .expect("confirmed cache entry should resolve");
        assert_eq!(resolved["cached.pkg"].version, "1.0.0");
    }

    #[test]
    fn path_dependency_resolves_with_transitive_registry_dependency() {
        let (registry_dir, registry) = test_registry();
        install_fake(&registry, "registry.leaf", "2.0.0");
        let project = tempfile::tempdir().unwrap();
        let local = project.path().join("local");
        std::fs::create_dir(&local).unwrap();
        std::fs::write(
            local.join("hew.toml"),
            concat!(
                "[package]\n",
                "name = \"local\"\n",
                "version = \"1.2.3\"\n",
                "\n[dependencies]\n",
                "\"registry.leaf\" = \"2.0.0\"\n",
            ),
        )
        .unwrap();
        let manifest = test_manifest(BTreeMap::from([(
            "local".to_string(),
            DepSpec::Table(DepTable {
                version: "*".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: None,
                path: Some("local".to_string()),
            }),
        )]));

        let resolved = resolve_all_from_root(&manifest, project.path(), &registry).unwrap();
        assert_eq!(resolved["local"].version, "1.2.3");
        assert_eq!(resolved["registry.leaf"].version, "2.0.0");
        assert_eq!(
            resolved["local"].source,
            PackageSource::Path(local.canonicalize().unwrap())
        );
        drop(registry_dir);
    }

    /// A workspace at `root` with members `a` (1.0.0), and `app` depending on
    /// `a` with `requirement`; returns the loaded workspace and app manifest.
    fn workspace_with_app(
        root: &Path,
        requirement: &str,
    ) -> (crate::workspace::Workspace, HewManifest) {
        for (dir, manifest) in [
            (
                "libs/a",
                "[package]\nname = \"a\"\nversion = \"1.0.0\"\n".to_string(),
            ),
            (
                "apps/app",
                format!(
                    "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n\
                     \"a\" = \"{requirement}\"\n"
                ),
            ),
        ] {
            std::fs::create_dir_all(root.join(dir)).unwrap();
            std::fs::write(root.join(dir).join("hew.toml"), manifest).unwrap();
        }
        std::fs::write(
            root.join("hew.toml"),
            "[workspace]\nmembers = [\"libs/a\", \"apps/app\"]\n",
        )
        .unwrap();
        let workspace = crate::workspace::load(root).unwrap();
        let app = manifest::parse_manifest(&root.join("apps/app/hew.toml")).unwrap();
        (workspace, app)
    }

    #[test]
    fn workspace_member_resolves_from_its_directory() {
        let (_registry_dir, registry) = test_registry();
        // A registry copy of `a` must not be chosen over the member.
        install_fake(&registry, "a", "1.0.0");
        let root = tempfile::tempdir().unwrap();
        let (workspace, app) = workspace_with_app(root.path(), "1.0.0");
        let sources = RegistrySources::default_source().with_workspace(&workspace);
        let app_root = root.path().join("apps/app");

        let resolved =
            resolve_all_from_root_with_sources(&app, &app_root, &registry, &sources).unwrap();

        let member_dir = root.path().join("libs/a").canonicalize().unwrap();
        assert_eq!(resolved["a"].source, PackageSource::Path(member_dir));
        assert_eq!(resolved["a"].direct_path.as_deref(), Some("../../libs/a"));
    }

    #[test]
    fn workspace_member_requirement_mismatch_is_refused_not_fetched() {
        let (_registry_dir, registry) = test_registry();
        install_fake(&registry, "a", "0.3.0");
        let root = tempfile::tempdir().unwrap();
        let (workspace, app) = workspace_with_app(root.path(), "0.3.0");
        let sources = RegistrySources::default_source().with_workspace(&workspace);

        let error = resolve_all_from_root_with_sources(
            &app,
            &root.path().join("apps/app"),
            &registry,
            &sources,
        )
        .unwrap_err();

        assert_eq!(
            error.to_string(),
            "E_WORKSPACE_REQUIREMENT: app requires a `0.3.0`, but the workspace member a is 1.0.0"
        );
    }

    #[test]
    fn registry_package_depending_on_a_member_name_gets_the_member() {
        let (_registry_dir, registry) = test_registry();
        install_fake_package(
            &registry,
            "outside",
            "1.0.0",
            &[FakeDep {
                name: "a",
                version: "1.0.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        let root = tempfile::tempdir().unwrap();
        let (workspace, mut app) = workspace_with_app(root.path(), "1.0.0");
        app.dependencies.clear();
        app.dependencies
            .insert("outside".to_string(), DepSpec::Version("1.0.0".to_string()));
        let sources = RegistrySources::default_source().with_workspace(&workspace);

        let resolved = resolve_all_from_root_with_sources(
            &app,
            &root.path().join("apps/app"),
            &registry,
            &sources,
        )
        .unwrap();

        let member_dir = root.path().join("libs/a").canonicalize().unwrap();
        assert_eq!(resolved["a"].source, PackageSource::Path(member_dir));
        assert!(matches!(
            resolved["outside"].source,
            PackageSource::Registry { .. }
        ));
    }

    #[test]
    fn workspace_lock_paths_are_relative() {
        let root = tempfile::tempdir().unwrap();
        let a = root.path().join("db/sql");
        let b = root.path().join("db/sqlite");
        std::fs::create_dir_all(&a).unwrap();
        std::fs::create_dir_all(&b).unwrap();
        assert_eq!(
            workspace_lock_path(&b, &a.canonicalize().unwrap()),
            "../sql"
        );
        assert_eq!(workspace_lock_path(&a, &a.canonicalize().unwrap()), ".");
    }

    #[test]
    fn registry_manifest_rejects_every_path_dependency_spelling() {
        for (index, path) in ["relative", "../../escape", "/absolute/escape"]
            .into_iter()
            .enumerate()
        {
            let (_dir, registry) = test_registry();
            let package = registry.package_dir_for(
                &crate::config::default_registry_identity(),
                "registry.parent",
                "1.0.0",
            );
            std::fs::create_dir_all(&package).unwrap();
            std::fs::write(
                package.join("hew.toml"),
                format!(
                    "[package]\nname = \"registry.parent\"\nversion = \"1.0.0\"\n\n[dependencies]\nevil = {{ path = {path:?} }}\n"
                ),
            )
            .unwrap();
            let manifest = test_manifest(BTreeMap::from([(
                "registry.parent".to_string(),
                DepSpec::Version("1.0.0".to_string()),
            )]));

            let error = resolve_all(&manifest, &registry)
                .expect_err(&format!("path spelling {index} must be rejected"));
            assert!(matches!(
                error,
                ResolveError::RegistryPathDependency { ref path, .. } if path
                    == ["relative", "../../escape", "/absolute/escape"][index]
            ));
        }
    }

    #[test]
    fn same_package_from_different_registry_identities_conflicts() {
        let (_dir, registry) = test_registry();
        let registry_a = "https://a.example/api/v1".to_string();
        let registry_b = "https://b.example/api/v1".to_string();
        for (identity, parent) in [(&registry_a, "left"), (&registry_b, "right")] {
            let package = registry.package_dir_for(identity, parent, "1.0.0");
            std::fs::create_dir_all(&package).unwrap();
            std::fs::write(
                package.join("hew.toml"),
                format!(
                    "[package]\nname = \"{parent}\"\nversion = \"1.0.0\"\n\n[dependencies]\nshared = \"1.0.0\"\n"
                ),
            )
            .unwrap();
        }
        let table = |registry: &str| {
            DepSpec::Table(DepTable {
                version: "1.0.0".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: Some(registry.to_string()),
                path: None,
            })
        };
        let manifest = test_manifest(BTreeMap::from([
            ("left".to_string(), table("a")),
            ("right".to_string(), table("b")),
        ]));
        let sources = RegistrySources::new(
            crate::config::default_registry_identity(),
            None,
            BTreeMap::from([
                ("a".to_string(), registry_a.clone()),
                ("b".to_string(), registry_b.clone()),
            ]),
        );

        let error =
            resolve_all_from_root_with_sources(&manifest, Path::new("."), &registry, &sources)
                .unwrap_err();
        assert!(matches!(
            error,
            ResolveError::ConflictingSources {
                package,
                first: PackageSource::Registry { registry: first },
                second: PackageSource::Registry { registry: second },
            } if package == "shared"
                && BTreeSet::from([first.clone(), second.clone()])
                    == BTreeSet::from([registry_a, registry_b])
        ));
    }

    #[test]
    fn missing_path_dependency_is_named() {
        let (_registry_dir, registry) = test_registry();
        let project = tempfile::tempdir().unwrap();
        let manifest = test_manifest(BTreeMap::from([(
            "missing".to_string(),
            DepSpec::Table(DepTable {
                version: "*".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: None,
                path: Some("does-not-exist".to_string()),
            }),
        )]));

        let error = resolve_all_from_root(&manifest, project.path(), &registry).unwrap_err();
        let message = error.to_string();
        assert!(message.contains("missing"));
        assert!(message.contains("does-not-exist"));
    }

    #[test]
    fn dependency_cannot_combine_path_and_registry() {
        let (_dir, registry) = test_registry();
        let project = tempfile::tempdir().unwrap();
        let local = project.path().join("local");
        std::fs::create_dir(&local).unwrap();
        let manifest = test_manifest(BTreeMap::from([(
            "local".to_string(),
            DepSpec::Table(DepTable {
                version: "*".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: Some("internal".to_string()),
                path: Some("local".to_string()),
            }),
        )]));

        let error = resolve_all_from_root(&manifest, project.path(), &registry).unwrap_err();
        assert!(matches!(
            error,
            ResolveError::PathAndRegistry { package } if package == "local"
        ));
    }

    // ── Display / Error impls ───────────────────────────────────────────

    #[test]
    fn error_display_invalid_req() {
        let err = VersionReq::parse("xyz").unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("invalid version requirement"));
        assert!(msg.contains("xyz"));
    }

    #[test]
    fn error_display_no_match() {
        let err = ResolveError::NoMatchingVersion {
            package: "foo".to_string(),
            requirement: "^1.0".to_string(),
        };
        let msg = err.to_string();
        assert!(msg.contains("foo"));
        assert!(msg.contains("^1.0"));
    }

    #[test]
    fn error_display_unresolvable() {
        let err = ResolveError::UnresolvableDeps {
            failures: vec![UnresolvedDep {
                package: "a".to_string(),
                requirements: vec!["1.0".to_string(), "^1.2".to_string()],
                registry: crate::config::default_registry_identity(),
                registry_selector: None,
            }],
        };
        let msg = err.to_string();
        assert!(msg.contains("unresolvable"));
        assert!(msg.contains('a'));
        assert!(msg.contains("1.0"));
        assert!(msg.contains("^1.2"));
    }

    #[test]
    fn unresolved_dependency_preserves_named_registry() {
        let (_dir, reg) = test_registry();
        let mut dependencies = BTreeMap::new();
        dependencies.insert(
            "corp.auth".to_string(),
            DepSpec::Table(DepTable {
                version: "^1.0".to_string(),
                optional: None,
                features: None,
                default_features: None,
                registry: Some("internal".to_string()),
                path: None,
            }),
        );
        let manifest = HewManifest {
            package: Package {
                name: "app".to_string(),
                version: "0.1.0".to_string(),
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
                edition: crate::manifest::default_edition(),
                hew: None,
                main: None,
            },
            dependencies,
            dev_dependencies: BTreeMap::new(),
            features: BTreeMap::new(),
            native: None,
            generate: Vec::new(),
        };

        let internal = "https://registry.internal.example/api/v1".to_string();
        let sources = RegistrySources::new(
            crate::config::default_registry_identity(),
            None,
            BTreeMap::from([("internal".to_string(), internal.clone())]),
        );
        let err = resolve_all_from_root_with_sources(&manifest, Path::new("."), &reg, &sources)
            .unwrap_err();
        let ResolveError::UnresolvableDeps { failures } = err else {
            panic!("expected unresolved dependency");
        };
        assert_eq!(failures.len(), 1);
        assert_eq!(failures[0].package, "corp.auth");
        assert_eq!(failures[0].registry, internal);
        assert_eq!(failures[0].registry_selector.as_deref(), Some("internal"));
    }

    // ── resolve_version_from_entries ─────────────────────────────────

    fn sample_entry(name: &str, vers: &str) -> IndexEntry {
        IndexEntry {
            name: name.to_string(),
            registry_name: None,
            vers: vers.to_string(),
            deps: vec![],
            features: std::collections::BTreeMap::new(),
            cksum: format!("sha256:fake_{vers}"),
            sig: "ed25519:sig".to_string(),
            key_fp: "SHA256:key".to_string(),
            yanked: crate::index::YankStatus::Bool(false),
            yanked_reason: None,
            tombstoned_at: None,
            edition: None,
            hew: None,
            dl: None,
            registry_sig: None,
            registry_key_fp: None,
            published_at: None,
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod entry_selection {
        use super::*;
        use proptest::prelude::*;

        fn requirement() -> impl Strategy<Value = (String, semver::VersionReq)> {
            let operator = prop::sample::select(&["^", "~", ">=", ">", "<=", "<", "=", ""][..]);
            prop_oneof![
                Just(("*".to_owned(), semver::VersionReq::STAR)),
                (operator, 0u64..3, 0u64..4, prop::option::of(0u64..5)).prop_map(
                    |(op, major, minor, patch)| {
                        let short = format!("{op}{major}.{minor}");
                        let full = format!("{short}.{}", patch.unwrap_or(0));
                        let exact = if op.is_empty() { "=" } else { "" };
                        let model = semver::VersionReq::parse(&format!("{exact}{full}")).unwrap();
                        (if patch.is_some() { full } else { short }, model)
                    }
                ),
            ]
        }

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(128))]

            #[test]
            fn from_entries_selects_highest_eligible_version(
                requirements in prop::collection::vec(requirement(), 1..=2),
                rows in prop::collection::vec((
                    0u64..4, 0u64..5, 0u64..16,
                    any::<bool>(), any::<bool>(),
                    prop::sample::select(&[
                        (None, true),
                        (Some("*"), true),
                        (Some("<0.0.1"), false),
                        (Some(">=9999.0.0"), false),
                        (Some("invalid"), false),
                    ][..]),
                ), 0..20),
            ) {
                let mut entries = Vec::new();
                let mut candidates = Vec::new();
                let mut compiler_excluded_match = false;
                let mut newest_past = None;
                let mut published = std::collections::BTreeSet::new();
                for (major, minor, patch, yanked, tombstone, (compiler_range, compatible)) in rows {
                    let version = semver::Version::new(major, minor, patch);
                    if !published.insert(version.clone()) {
                        continue;
                    }
                    let mut entry = sample_entry("pkg", &version.to_string());
                    entry.yanked = if yanked && tombstone {
                        crate::index::YankStatus::Tombstone("withdrawn".to_owned())
                    } else {
                        crate::index::YankStatus::Bool(yanked)
                    };
                    entry.hew = compiler_range.map(str::to_owned);
                    if !yanked && requirements.iter().all(|(_, req)| req.matches(&version)) {
                        if compatible {
                            candidates.push((version, entry.cksum.clone()));
                        } else {
                            compiler_excluded_match = true;
                            if compiler_range == Some("<0.0.1") {
                                newest_past = newest_past.max(Some(version));
                            }
                        }
                    }
                    entries.push(entry);
                }

                let spellings: Vec<_> = requirements.into_iter().map(|(text, _)| text).collect();
                let actual = match spellings.as_slice() {
                    [only] => resolve_version_from_entries(&entries, only),
                    many => resolve_version_from_entries_with_requirements(&entries, many),
                };
                let expected = candidates.into_iter().max();
                let stopped = newest_past > expected.as_ref().map(|(version, _)| version.clone());
                if stopped || (expected.is_none() && compiler_excluded_match) {
                    prop_assert!(matches!(actual, Err(ResolveError::CompilerRange { .. })), "{actual:?}");
                } else {
                    let selected = actual?.map(|entry| (entry.version, entry.checksum));
                    prop_assert_eq!(selected, expected.map(|(v, sum)| (v.to_string(), sum)));
                }
            }
        }
    }

    #[test]
    fn from_entries_skip_versions_whose_compiler_range_excludes_this_compiler() {
        let mut newer = sample_entry("pkg", "2.0.0");
        newer.hew = Some(">=9.0.0".to_string());
        let mut older = sample_entry("pkg", "1.0.0");
        older.hew = Some("<9.0.0".to_string());
        let resolved = resolve_version_from_entries(&[older.clone(), newer.clone()], "*")
            .unwrap()
            .unwrap();
        assert_eq!(resolved.version, "1.0.0");

        // Negative control: without the bound the highest version wins.
        newer.hew = None;
        let resolved = resolve_version_from_entries(&[older, newer], "*")
            .unwrap()
            .unwrap();
        assert_eq!(resolved.version, "2.0.0");
    }

    #[test]
    fn from_entries_stop_at_a_version_made_for_an_earlier_compiler() {
        let unlimited = sample_entry("pkg", "0.7.4");
        let mut limited = sample_entry("pkg", "0.7.5");
        limited.hew = Some(">=0.0.1, <0.0.2".to_string());
        let mut future = sample_entry("pkg", "0.7.6");
        future.hew = Some(">=9999.0.0".to_string());
        let error = resolve_version_from_entries(&[unlimited, limited, future], "^0.7")
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("pkg@0.7.5 requires hew `>=0.0.1, <0.0.2`"),
            "{error}"
        );
        assert!(
            error.contains("`pkg` was made for an earlier Hew"),
            "{error}"
        );
        assert!(!error.contains("0.7.4"), "{error}");
    }

    #[test]
    fn from_entries_name_the_range_when_every_match_is_excluded() {
        let mut only = sample_entry("pkg", "2.0.0");
        only.hew = Some(">=9.0.0".to_string());
        let mut garbled = sample_entry("pkg", "2.1.0");
        garbled.hew = Some("not a range".to_string());
        let error = resolve_version_from_entries(&[only, garbled], "^2").unwrap_err();
        let message = error.to_string();
        assert!(message.starts_with("E_PKG_COMPILER_RANGE"), "{message}");
        assert!(
            message.contains("pkg@2.0.0 requires hew `>=9.0.0`"),
            "{message}"
        );
        assert!(
            message.contains("pkg@2.1.0 requires hew `not a range`"),
            "{message}"
        );
    }

    #[test]
    fn from_entries_carries_sig_and_key_fp() {
        let mut entry = sample_entry("pkg", "1.0.0");
        entry.sig = "ed25519:abc123".to_string();
        entry.key_fp = "SHA256:mykey".to_string();
        entry.dl = Some("https://cdn.example.com/pkg/1.0.0.tar.zst".to_string());

        let resolved = resolve_version_from_entries(&[entry], "*")
            .unwrap()
            .unwrap();
        assert_eq!(resolved.sig, "ed25519:abc123");
        assert_eq!(resolved.key_fp, "SHA256:mykey");
        assert_eq!(
            resolved.dl.as_deref(),
            Some("https://cdn.example.com/pkg/1.0.0.tar.zst")
        );
    }
}
