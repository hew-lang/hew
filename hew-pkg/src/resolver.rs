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
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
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
    /// A resolver pass repeated without changing its accumulated state.
    NoProgress,
    /// Resolution exceeded its finite pass limit.
    ProgressLimitExceeded {
        /// Maximum number of passes attempted.
        limit: usize,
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
            Self::NoProgress => {
                f.write_str("dependency resolution repeated without making progress")
            }
            Self::ProgressLimitExceeded { limit } => write!(
                f,
                "dependency resolution exceeded the finite limit of {limit} passes"
            ),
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
            | Self::NoProgress
            | Self::ProgressLimitExceeded { .. } => None,
        }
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

        let has_operator = trimmed.starts_with('^')
            || trimmed.starts_with('~')
            || trimmed.starts_with('>')
            || trimmed.starts_with('<')
            || trimmed.starts_with('=');

        let req_str = if has_operator {
            let (prefix, version_part) = split_operator(trimmed);
            let normalized = normalize_version(version_part.trim());
            format!("{prefix}{normalized}")
        } else {
            // Bare version → exact match.
            let normalized = normalize_version(trimmed);
            format!("={normalized}")
        };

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

#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct PackageState {
    requirements: BTreeSet<String>,
    direct_requirement: Option<String>,
    requested_features: BTreeSet<String>,
    use_default_features: bool,
    registry_selector: Option<String>,
    source: Option<PackageSource>,
    direct_path: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct ExpandedState {
    version: String,
    requested_features: BTreeSet<String>,
    use_default_features: bool,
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
struct FailureState {
    requirements: BTreeSet<String>,
    registry: String,
    registry_selector: Option<String>,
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
    fn kept(&self, registry: &str, package: &str) -> Option<&semver::Version> {
        self.kept.get(&(registry.to_owned(), package.to_owned()))
    }

    /// The entry in `registry` that a graph takes for `package`: the version
    /// it keeps, also if that was yanked since, or else the best one.
    ///
    /// # Errors
    ///
    /// Returns [`ResolveError`] when a requirement does not parse or every
    /// version that they admit excludes this compiler.
    pub(crate) fn select_entry(
        &self,
        registry: &str,
        package: &str,
        entries: &[IndexEntry],
        requirements: &[String],
    ) -> Result<Option<ResolvedEntry>, ResolveError> {
        let kept = self.kept(registry, package).and_then(|kept| {
            let entry = entries
                .iter()
                .find(|entry| semver::Version::parse(&entry.vers).is_ok_and(|v| v == *kept))?;
            let admitted = std::iter::once((kept.clone(), ()));
            best_compatible(package, requirements, admitted, |_, ()| {
                Ok(entry.hew.clone())
            })
            .ok()??;
            Some(resolved_entry(entry.vers.clone(), entry))
        });
        if kept.is_some() {
            return Ok(kept);
        }
        resolve_version_from_entries_with_requirements(entries, requirements)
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

enum VisitControl {
    Continue,
    Restart,
}

enum PassOutcome {
    Resolved(BTreeMap<String, ResolvedPackage>),
    Restart(BTreeMap<String, PackageState>),
    Unresolved(Vec<UnresolvedDep>),
}

struct ResolverPass<'a> {
    registry: &'a Registry,
    registry_sources: &'a RegistrySources,
    root: &'a Path,
    /// The root package's name, the requester of its direct dependencies.
    root_name: &'a str,
    pinned_registry_paths: Option<&'a BTreeMap<(String, String, String), PathBuf>>,
    available_versions: BTreeMap<(String, String), Vec<semver::Version>>,
    package_states: BTreeMap<String, PackageState>,
    selected_versions: BTreeMap<String, String>,
    expanded_states: BTreeMap<String, ExpandedState>,
    failures: BTreeMap<String, FailureState>,
    manifest_cache: BTreeMap<(PackageSource, String, String), CachedManifest>,
}

impl<'a> ResolverPass<'a> {
    fn with_seed(
        registry: &'a Registry,
        registry_sources: &'a RegistrySources,
        root: &'a Path,
        root_name: &'a str,
        confirmed_versions: Option<&'a BTreeMap<(String, String), BTreeSet<String>>>,
        pinned_registry_paths: Option<&'a BTreeMap<(String, String, String), PathBuf>>,
        package_states: BTreeMap<String, PackageState>,
    ) -> Self {
        let available_versions = pinned_registry_paths.map_or_else(
            || available_versions(registry, registry_sources, confirmed_versions),
            |paths| {
                let mut versions = BTreeMap::<(String, String), Vec<semver::Version>>::new();
                for (registry, name, version) in paths.keys() {
                    if let Ok(version) = semver::Version::parse(version) {
                        versions
                            .entry((registry.clone(), name.clone()))
                            .or_default()
                            .push(version);
                    }
                }
                versions
            },
        );
        Self {
            registry,
            registry_sources,
            root,
            root_name,
            pinned_registry_paths,
            available_versions,
            package_states,
            selected_versions: BTreeMap::new(),
            expanded_states: BTreeMap::new(),
            failures: BTreeMap::new(),
            manifest_cache: BTreeMap::new(),
        }
    }

    fn resolve_manifest(mut self, manifest: &HewManifest) -> Result<PassOutcome, ResolveError> {
        for request in root_requests(manifest, self.root, self.registry_sources)? {
            match self.visit_request(request, &[])? {
                VisitControl::Continue => {}
                VisitControl::Restart => return Ok(PassOutcome::Restart(self.package_states)),
            }
        }

        if self.failures.is_empty() {
            let resolved = self
                .selected_versions
                .iter()
                .map(|(name, version)| {
                    let state = self
                        .package_states
                        .get(name)
                        .expect("selected package must have accumulated state");
                    (
                        name.clone(),
                        ResolvedPackage {
                            version: version.clone(),
                            requirements: state.requirements.iter().cloned().collect(),
                            direct_requirement: state.direct_requirement.clone(),
                            source: state
                                .source
                                .clone()
                                .expect("selected package must have a source"),
                            direct_path: state.direct_path.clone(),
                        },
                    )
                })
                .collect();
            Ok(PassOutcome::Resolved(resolved))
        } else {
            let failures = self
                .failures
                .into_iter()
                .map(|(package, failure)| UnresolvedDep {
                    package,
                    requirements: failure.requirements.into_iter().collect(),
                    registry: failure.registry,
                    registry_selector: failure.registry_selector,
                })
                .collect();
            Ok(PassOutcome::Unresolved(failures))
        }
    }

    fn visit_request(
        &mut self,
        request: DepRequest,
        path: &[String],
    ) -> Result<VisitControl, ResolveError> {
        validate_package_name(&request.name)?;

        if let Some(index) = path.iter().position(|node| node == &request.name) {
            let mut cycle = path[index..].to_vec();
            cycle.push(request.name.clone());
            return Err(ResolveError::CircularDependency { cycle });
        }

        let request = self.bind_workspace_member(request, path)?;

        let request_source = request.source.clone();
        let (requirements, requested_features, use_default_features) = {
            let state = self.package_states.entry(request.name.clone()).or_default();
            if state
                .source
                .as_ref()
                .is_some_and(|source| source != &request_source)
            {
                return Err(ResolveError::ConflictingSources {
                    package: request.name,
                    first: state.source.clone().expect("checked existing source"),
                    second: request_source,
                });
            }
            state.source.get_or_insert_with(|| request_source.clone());
            state.requirements.insert(request.requirement.clone());
            if state.direct_requirement.is_none() {
                state
                    .direct_requirement
                    .clone_from(&request.direct_requirement);
            }
            if state.registry_selector.is_none() {
                state
                    .registry_selector
                    .clone_from(&request.registry_selector);
            }
            if state.direct_path.is_none() {
                state.direct_path.clone_from(&request.direct_path);
            }
            state
                .requested_features
                .extend(request.features.iter().cloned());
            state.use_default_features |= request.use_default_features;
            (
                state.requirements.iter().cloned().collect::<Vec<_>>(),
                state.requested_features.clone(),
                state.use_default_features,
            )
        };

        let Some(version) = self.select_version(&request, &request_source, &requirements)? else {
            return Ok(VisitControl::Continue);
        };

        self.failures.remove(&request.name);
        self.selected_versions
            .insert(request.name.clone(), version.clone());

        let expanded = ExpandedState {
            version: version.clone(),
            requested_features,
            use_default_features,
        };

        if let Some(previous) = self.expanded_states.get(&request.name) {
            if previous.version != expanded.version {
                return Ok(VisitControl::Restart);
            }
            if previous == &expanded {
                return Ok(VisitControl::Continue);
            }
        }

        let state_snapshot = self
            .package_states
            .get(&request.name)
            .expect("package state must exist after merging request")
            .clone();
        let dependency_requests = {
            let registry_sources = self.registry_sources.clone();
            let cached = self.load_manifest(&request.name, &version, &request_source)?;
            dependency_requests_from_manifest(
                &cached.manifest,
                &state_snapshot,
                &cached.root,
                &request_source,
                &registry_sources,
            )?
        };

        self.expanded_states.insert(request.name.clone(), expanded);

        let mut next_path = path.to_vec();
        next_path.push(request.name);

        for dependency_request in dependency_requests {
            match self.visit_request(dependency_request, &next_path)? {
                VisitControl::Continue => {}
                VisitControl::Restart => return Ok(VisitControl::Restart),
            }
        }

        Ok(VisitControl::Continue)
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
        request: &DepRequest,
        source: &PackageSource,
        requirements: &[String],
    ) -> Result<Option<String>, ResolveError> {
        match source {
            PackageSource::Registry { registry } | PackageSource::Local { registry } => {
                let version =
                    self.registry_version(registry, &request.name, source, requirements)?;
                if version.is_none() {
                    self.failures
                        .entry(request.name.clone())
                        .and_modify(|failure| {
                            failure.requirements.extend(requirements.iter().cloned());
                            if failure.registry_selector.is_none() {
                                failure
                                    .registry_selector
                                    .clone_from(&request.registry_selector);
                            }
                        })
                        .or_insert_with(|| FailureState {
                            requirements: requirements.iter().cloned().collect(),
                            registry: registry.clone(),
                            registry_selector: request.registry_selector.clone(),
                        });
                }
                Ok(version)
            }
            PackageSource::Path(path) => self
                .load_path_manifest(&request.name, path, requirements)
                .map(Some),
        }
    }

    fn registry_version(
        &mut self,
        registry: &str,
        package: &str,
        source: &PackageSource,
        requirements: &[String],
    ) -> Result<Option<String>, ResolveError> {
        // Read the manifest from the same pinned generation that will supply
        // the package. A lock narrows the candidates, never the compiler check.
        let versions = self
            .available_versions
            .get(&(registry.to_owned(), package.to_owned()))
            .cloned()
            .unwrap_or_default();
        let kept = self
            .registry_sources
            .kept(registry, package)
            .filter(|kept| versions.contains(kept))
            .cloned();
        let mut select = |versions: Vec<semver::Version>| {
            let selected = best_compatible(
                package,
                requirements,
                versions.into_iter().map(|version| (version, ())),
                |version, ()| {
                    let cached = self.load_manifest(package, &version.to_string(), source)?;
                    Ok(cached.manifest.package.hew.clone())
                },
            )?;
            Ok(selected.map(|(version, ())| version.to_string()))
        };
        if let Some(Ok(Some(version))) = kept.map(|kept| select(vec![kept])) {
            return Ok(Some(version));
        }
        select(versions)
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
                    let root = self.pinned_registry_paths.map_or_else(
                        || self.registry.package_dir_for(registry, package, version),
                        |paths| {
                            paths
                                .get(&(registry.clone(), package.to_string(), version.to_string()))
                                .expect("locked available versions must have a pinned path")
                                .clone()
                        },
                    );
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

/// Split a version string with an operator prefix into `(operator, version)`.
fn split_operator(s: &str) -> (&str, &str) {
    if s.starts_with(">=") || s.starts_with("<=") || s.starts_with("!=") {
        s.split_at(2)
    } else {
        // Single-char operators: ^, ~, >, <, =
        s.split_at(1)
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
            if !hew_compile::compiler_supports(&range).unwrap_or(false) {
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
            let mut resolver = ResolverPass::with_seed(
                registry,
                sources,
                root,
                root_name,
                None,
                None,
                BTreeMap::new(),
            );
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
    let source = PackageSource::Registry {
        registry: sources.default_registry().to_owned(),
    };
    let mut pass = ResolverPass::with_seed(
        registry,
        &sources,
        Path::new("."),
        "",
        None,
        None,
        BTreeMap::new(),
    );
    pass.registry_version(
        sources.default_registry(),
        package_name,
        &source,
        requirements,
    )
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
    const MAX_RESOLUTION_PASSES: usize = 1024;

    let registry_sources = &registry_sources.with_root_paths(manifest, root)?;
    let mut seed_states = BTreeMap::new();
    for _ in 0..MAX_RESOLUTION_PASSES {
        let previous_seed_states = seed_states.clone();
        let pass = ResolverPass::with_seed(
            registry,
            registry_sources,
            root,
            &manifest.package.name,
            confirmed_versions,
            pinned_registry_paths,
            seed_states,
        );
        match pass.resolve_manifest(manifest)? {
            PassOutcome::Resolved(resolved) => return Ok(resolved),
            PassOutcome::Restart(next_seed_states) => {
                if next_seed_states == previous_seed_states {
                    return Err(ResolveError::NoProgress);
                }
                seed_states = next_seed_states;
            }
            PassOutcome::Unresolved(failures) => {
                return Err(ResolveError::UnresolvableDeps { failures });
            }
        }
    }
    Err(ResolveError::ProgressLimitExceeded {
        limit: MAX_RESOLUTION_PASSES,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::manifest::{DepTable, Package};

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
    fn resolve_exact_version() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "std.net.http", "1.0.0");
        install_fake(&reg, "std.net.http", "2.0.0");

        let version = resolve_version("std.net.http", "1.0.0", &reg).unwrap();
        assert_eq!(version, "1.0.0");
    }

    #[test]
    fn resolve_star_picks_highest() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.0.0");
        install_fake(&reg, "mypkg", "2.3.0");
        install_fake(&reg, "mypkg", "2.1.0");

        let version = resolve_version("mypkg", "*", &reg).unwrap();
        assert_eq!(version, "2.3.0");
    }

    #[test]
    fn resolve_caret_picks_highest_compatible() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.0.0");
        install_fake(&reg, "mypkg", "1.5.0");
        install_fake(&reg, "mypkg", "1.9.3");
        install_fake(&reg, "mypkg", "2.0.0");

        let version = resolve_version("mypkg", "^1.0", &reg).unwrap();
        assert_eq!(version, "1.9.3");
    }

    #[test]
    fn resolve_tilde_picks_highest_patch() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.2.0");
        install_fake(&reg, "mypkg", "1.2.5");
        install_fake(&reg, "mypkg", "1.3.0");

        let version = resolve_version("mypkg", "~1.2", &reg).unwrap();
        assert_eq!(version, "1.2.5");
    }

    #[test]
    fn resolve_gte_picks_highest() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "0.9.0");
        install_fake(&reg, "mypkg", "1.0.0");
        install_fake(&reg, "mypkg", "3.0.0");

        let version = resolve_version("mypkg", ">=1.0", &reg).unwrap();
        assert_eq!(version, "3.0.0");
    }

    #[test]
    fn resolve_no_matching_version() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.0.0");

        let err = resolve_version("mypkg", ">=2.0", &reg).unwrap_err();
        assert!(matches!(err, ResolveError::NoMatchingVersion { .. }));
    }

    #[test]
    fn resolve_missing_package() {
        let (_dir, reg) = test_registry();

        let err = resolve_version("nonexistent", "*", &reg).unwrap_err();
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

    #[test]
    fn resolve_two_part_exact() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "mypkg", "1.0.0");
        install_fake(&reg, "mypkg", "1.0.1");

        // "1.0" treated as exact "=1.0.0" — should NOT match 1.0.1.
        let version = resolve_version("mypkg", "1.0", &reg).unwrap();
        assert_eq!(version, "1.0.0");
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
    fn resolve_all_success() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "std.net.http", "1.0.0");
        install_fake(&reg, "std.net.http", "1.2.0");
        install_fake(&reg, "ecosystem.db.postgres", "2.0.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "std.net.http".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "ecosystem.db.postgres".to_string(),
                manifest::DepSpec::Version("2.0.0".to_string()),
            ),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved.len(), 2);
        assert_eq!(resolved["std.net.http"].version, "1.2.0");
        assert_eq!(resolved["ecosystem.db.postgres"].version, "2.0.0");
        assert_eq!(
            resolved["std.net.http"].direct_requirement.as_deref(),
            Some("^1.0")
        );
    }

    #[test]
    fn resolve_all_empty_deps() {
        let (_dir, reg) = test_registry();

        let manifest = test_manifest(BTreeMap::new());

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert!(resolved.is_empty());
    }

    #[test]
    fn resolve_all_collects_failures() {
        let (_dir, reg) = test_registry();
        install_fake(&reg, "std.net.http", "1.0.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "std.net.http".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "missing.one".to_string(),
                manifest::DepSpec::Version("1.0".to_string()),
            ),
            (
                "missing.two".to_string(),
                manifest::DepSpec::Version(">=2.0".to_string()),
            ),
        ]));

        let err = resolve_all(&manifest, &reg).unwrap_err();
        match err {
            ResolveError::UnresolvableDeps { failures } => {
                assert_eq!(failures.len(), 2);
                let names: Vec<&str> = failures
                    .iter()
                    .map(|failure| failure.package.as_str())
                    .collect();
                assert!(names.contains(&"missing.one"));
                assert!(names.contains(&"missing.two"));
            }
            other => panic!("expected UnresolvableDeps, got: {other}"),
        }
    }

    #[test]
    fn resolve_all_includes_transitive_dependencies() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "app.alpha",
            "1.0.0",
            &[FakeDep {
                name: "shared.leaf",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "app.beta",
            "1.0.0",
            &[FakeDep {
                name: "shared.leaf",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake(&reg, "shared.leaf", "1.0.0");
        install_fake(&reg, "shared.leaf", "1.4.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "app.alpha".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "app.beta".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["app.alpha"].version, "1.0.0");
        assert_eq!(resolved["app.beta"].version, "1.0.0");
        assert_eq!(resolved["shared.leaf"].version, "1.4.0");
        assert!(resolved["shared.leaf"].direct_requirement.is_none());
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

    #[test]
    fn resolve_all_picks_highest_compatible_version_across_diamond() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "graph.left",
            "1.0.0",
            &[FakeDep {
                name: "graph.shared",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "graph.right",
            "1.0.0",
            &[FakeDep {
                name: "graph.shared",
                version: "^1.2",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake(&reg, "graph.shared", "1.0.0");
        install_fake(&reg, "graph.shared", "1.2.0");
        install_fake(&reg, "graph.shared", "1.8.0");
        install_fake(&reg, "graph.shared", "2.0.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "graph.left".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "graph.right".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["graph.shared"].version, "1.8.0");
        assert_eq!(
            resolved["graph.shared"].requirements,
            vec!["^1.0".to_string(), "^1.2".to_string()]
        );
    }

    #[test]
    fn resolve_all_converges_when_later_constraint_lowers_version() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "lowering.alpha",
            "1.0.0",
            &[FakeDep {
                name: "lowering.shared",
                version: "^1.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "lowering.beta",
            "1.0.0",
            &[FakeDep {
                name: "lowering.shared",
                version: "<=1.2.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake(&reg, "lowering.shared", "1.0.0");
        install_fake(&reg, "lowering.shared", "1.2.0");
        install_fake(&reg, "lowering.shared", "1.8.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "lowering.alpha".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "lowering.beta".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
        ]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["lowering.shared"].version, "1.2.0");
        assert_eq!(
            resolved["lowering.shared"].requirements,
            vec!["<=1.2.0".to_string(), "^1.0".to_string()]
        );
    }

    #[test]
    fn resolve_all_reports_incompatible_version_conflicts() {
        let (_dir, reg) = test_registry();
        install_fake_package(
            &reg,
            "conflict.left",
            "1.0.0",
            &[FakeDep {
                name: "conflict.shared",
                version: "1.0.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake_package(
            &reg,
            "conflict.right",
            "1.0.0",
            &[FakeDep {
                name: "conflict.shared",
                version: "2.0.0",
                optional: false,
                features: &[],
                default_features: true,
            }],
            &[],
        );
        install_fake(&reg, "conflict.shared", "1.0.0");
        install_fake(&reg, "conflict.shared", "2.0.0");

        let manifest = test_manifest(BTreeMap::from([
            (
                "conflict.left".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
            (
                "conflict.right".to_string(),
                manifest::DepSpec::Version("^1.0".to_string()),
            ),
        ]));

        let err = resolve_all(&manifest, &reg).unwrap_err();
        match err {
            ResolveError::UnresolvableDeps { failures } => {
                assert_eq!(failures.len(), 1);
                assert_eq!(failures[0].package, "conflict.shared");
                assert_eq!(
                    failures[0].requirements,
                    vec!["1.0.0".to_string(), "2.0.0".to_string()]
                );
            }
            other => panic!("expected UnresolvableDeps, got: {other}"),
        }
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
    fn resolve_all_unifies_feature_requests_across_graph() {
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

        let manifest = test_manifest(BTreeMap::from([(
            "feature.core".to_string(),
            manifest::DepSpec::Table(DepTable {
                version: "^1.0".to_string(),
                optional: None,
                features: Some(vec!["tls".to_string()]),
                default_features: Some(false),
                registry: None,
                path: None,
            }),
        )]));

        let resolved = resolve_all(&manifest, &reg).unwrap();
        assert_eq!(resolved["feature.core"].version, "1.0.0");
        assert_eq!(resolved["feature.tls"].version, "1.1.0");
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
            let operator = prop::sample::select(&["^", "~", ">=", ">", "<=", "<", "="][..]);
            prop_oneof![
                Just(("*".to_owned(), semver::VersionReq::STAR)),
                (operator, 0u64..3, 0u64..4, prop::option::of(0u64..5)).prop_map(
                    |(op, major, minor, patch)| {
                        let short = format!("{op}{major}.{minor}");
                        let full = format!("{short}.{}", patch.unwrap_or(0));
                        let model = semver::VersionReq::parse(&full).unwrap();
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
