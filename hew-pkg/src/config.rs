//! Global configuration for the Hew package manager (`~/.hew/config.toml`).

use std::fmt;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

pub use crate::paths::{hew_home, home_dir};

/// Top-level configuration loaded from `~/.hew/config.toml`.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct PkgConfig {
    /// Default values used when creating new projects.
    #[serde(default)]
    pub defaults: Option<Defaults>,
    /// Registry location override.
    #[serde(default)]
    pub registry: Option<RegistryConfig>,
    /// Named alternative registries.
    #[serde(default)]
    pub registries: Option<std::collections::BTreeMap<String, RemoteRegistry>>,
}

impl PkgConfig {
    /// The fingerprints a registry must sign its proofs with, or `None` when
    /// they are not known. They belong to the registry, whichever entries of the
    /// configuration lead to it: a key counts only if every entry that names
    /// keys for this registry names it.
    #[must_use]
    pub fn signing_keys(&self, registry: &str) -> Option<Vec<String>> {
        let default = self
            .registry
            .as_ref()
            .filter(|_| default_registry_identity() == registry)
            .and_then(|entry| entry.signing_keys.as_ref());
        let named = self
            .registries
            .iter()
            .flat_map(std::collections::BTreeMap::values)
            .filter(|entry| registry_identity(&entry.api) == registry)
            .filter_map(|entry| entry.signing_keys.as_ref());
        default
            .into_iter()
            .chain(named)
            .cloned()
            .reduce(|mut keys, other| {
                keys.retain(|key| other.contains(key));
                keys
            })
            .or_else(|| {
                let keys = crate::trust::OFFICIAL_REGISTRY_KEYS;
                (is_official(registry) && !keys.is_empty())
                    .then(|| keys.iter().map(ToString::to_string).collect())
            })
    }
}

/// Default values used by `hew init` and `hew wire emit --package`.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Defaults {
    /// Default author name inserted into new `hew.toml` manifests.
    pub author: Option<String>,
    /// Default SPDX license identifier (e.g. `"MIT"`).
    pub license: Option<String>,
}

/// Registry configuration.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct RegistryConfig {
    /// Override the global registry path (default `~/.hew/packages`).
    /// Supports `~` for the home directory.
    pub path: Option<String>,
    /// Fallback registry API URL used when the primary is unavailable.
    #[serde(default, rename = "fallback-api")]
    pub fallback_api: Option<String>,
    /// Package-name encoding at the selected primary API.
    #[serde(default, rename = "wire-names")]
    pub wire_names: Option<WireNames>,
    /// Package-name encoding at the explicitly selected fallback API.
    #[serde(default, rename = "fallback-wire-names")]
    pub fallback_wire_names: Option<WireNames>,
    /// Fingerprints of the keys this registry signs its proofs with. When set,
    /// a package without a proof from one of them is refused.
    #[serde(default, rename = "signing-keys")]
    pub signing_keys: Option<Vec<String>>,
}

/// A named remote registry.
#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct RemoteRegistry {
    /// URL of the git index repository.
    pub index: String,
    /// URL of the registry API.
    pub api: String,
    /// Package-name encoding; custom registries default to dotted names.
    #[serde(default, rename = "wire-names")]
    pub wire_names: Option<WireNames>,
    /// Explicit fallback for this source; global fallbacks are not inherited.
    #[serde(default, rename = "fallback-api")]
    pub fallback_api: Option<String>,
    /// Package-name encoding at this source's fallback API.
    #[serde(default, rename = "fallback-wire-names")]
    pub fallback_wire_names: Option<WireNames>,
    /// Fingerprints of the keys this registry signs its proofs with. When set,
    /// a package without a proof from one of them is refused.
    #[serde(default, rename = "signing-keys")]
    pub signing_keys: Option<Vec<String>>,
}

/// Package-name encoding at a registry protocol boundary.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum WireNames {
    /// Keep authored dotted names in HTTP paths and response identities.
    #[default]
    Dotted,
    /// Use slash-separated package paths and signed registry identities.
    Slash,
}

impl WireNames {
    pub(crate) fn for_api(api: &str) -> Self {
        if is_official(api) {
            Self::Slash
        } else {
            Self::Dotted
        }
    }
}

/// Whether `api` leads to the host of the official registry or its mirror,
/// however its URL is spelled.
pub(crate) fn is_official(api: &str) -> bool {
    host(api).is_some_and(|api| {
        [Some(DEFAULT_REGISTRY_API), DEFAULT_FALLBACK_API]
            .into_iter()
            .flatten()
            .any(|official| host(official) == Some(api.clone()))
    })
}

fn host(api: &str) -> Option<String> {
    let url = reqwest::Url::parse(api.trim()).ok()?;
    Some(url.host_str()?.trim_end_matches('.').to_string())
}

/// Default registry API URL.
pub const DEFAULT_REGISTRY_API: &str = "https://registry.hewpkg.com/api/v1";

/// Default package CDN URL.
pub const DEFAULT_REGISTRY_CDN: &str = "https://cdn.hewpkg.com";

/// Default fallback registry API URL.
pub const DEFAULT_FALLBACK_API: Option<&str> = Some("https://mirror.hewpkg.com/api/v1");

/// The default public registry index URL.
pub const DEFAULT_REGISTRY_INDEX: &str = "https://github.com/hew-lang/registry-index";

/// Canonical identity for a registry source.
///
/// The primary API URL is authoritative. Selector names and fallback URLs are
/// deliberately excluded so aliases for the same source share an identity,
/// while different default and named sources cannot collapse.
#[must_use]
pub fn registry_identity(api_url: &str) -> String {
    let trimmed = api_url.trim().trim_end_matches('/');
    let Some((scheme, remainder)) = trimmed.split_once("://") else {
        return trimmed.to_string();
    };
    let (authority, path) = remainder
        .split_once('/')
        .map_or((remainder, ""), |(authority, path)| (authority, path));
    let normalized_path = path.trim_end_matches('/');
    if normalized_path.is_empty() {
        format!(
            "{}://{}",
            scheme.to_ascii_lowercase(),
            authority.to_ascii_lowercase()
        )
    } else {
        format!(
            "{}://{}/{}",
            scheme.to_ascii_lowercase(),
            authority.to_ascii_lowercase(),
            normalized_path
        )
    }
}

/// Canonical identity of the default registry, which `HEW_REGISTRY` selects.
#[must_use]
pub fn default_registry_identity() -> String {
    registry_identity(&discover_registry().api)
}

/// Return canonical identities for all configured named registries.
#[must_use]
pub fn named_registry_identities(config: &PkgConfig) -> std::collections::BTreeMap<String, String> {
    config
        .registries
        .as_ref()
        .map(|registries| {
            registries
                .iter()
                .map(|(name, remote)| (name.clone(), registry_identity(&remote.api)))
                .collect()
        })
        .unwrap_or_default()
}

/// Errors that can occur when reading or parsing `~/.hew/config.toml`.
#[derive(Debug)]
pub enum ConfigError {
    Read {
        path: PathBuf,
        source: std::io::Error,
    },
    Parse {
        path: PathBuf,
        source: toml::de::Error,
    },
}

impl fmt::Display for ConfigError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Read { path, source } => {
                write!(f, "cannot read config '{}': {source}", path.display())
            }
            Self::Parse { path, source } => write!(
                f,
                "invalid config '{}': expected a valid TOML Hew package-manager config, found {source}",
                path.display()
            ),
        }
    }
}

impl std::error::Error for ConfigError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Read { source, .. } => Some(source),
            Self::Parse { source, .. } => Some(source),
        }
    }
}

/// Compiled-in registry endpoints.
#[derive(Debug, Clone)]
pub struct RegistryEndpoints {
    /// Base URL for the registry API (e.g. `https://registry.hewpkg.com/api/v1`).
    pub api: String,
    /// Base URL for the package CDN (e.g. `https://cdn.hewpkg.com`).
    pub cdn: Option<String>,
    /// Optional fallback API URL for read operations when the primary is down.
    pub fallback_api: Option<String>,
}

/// Return the registry endpoints: `HEW_REGISTRY` overrides the compiled-in
/// default API URL when set. Built-in CDN and mirror endpoints belong only to
/// the official primary; custom sources require an explicit fallback.
#[must_use]
pub fn discover_registry() -> RegistryEndpoints {
    let api = std::env::var("HEW_REGISTRY").unwrap_or_else(|_| DEFAULT_REGISTRY_API.to_string());
    let official = registry_identity(&api) == registry_identity(DEFAULT_REGISTRY_API);
    RegistryEndpoints {
        api,
        cdn: official.then(|| DEFAULT_REGISTRY_CDN.to_string()),
        fallback_api: official
            .then_some(DEFAULT_FALLBACK_API)
            .flatten()
            .map(std::string::ToString::to_string),
    }
}

/// Look up a named registry from the configuration.
///
/// Returns `None` if the registry name is not configured.
#[must_use]
pub fn get_named_registry(config: &PkgConfig, name: &str) -> Option<RemoteRegistry> {
    config
        .registries
        .as_ref()
        .and_then(|regs| regs.get(name).cloned())
}

/// Load the global configuration from `~/.hew/config.toml`.
///
/// Returns a default (empty) config if the file does not exist.
///
/// # Errors
///
/// Returns [`ConfigError`] when `~/.hew/config.toml` exists but cannot be read
/// or parsed as a valid Hew package-manager TOML config.
pub fn load_config() -> Result<PkgConfig, ConfigError> {
    load_config_from_path(&config_path())
}

fn load_config_from_path(path: &Path) -> Result<PkgConfig, ConfigError> {
    match std::fs::read_to_string(path) {
        Ok(text) => toml::from_str(&text).map_err(|source| ConfigError::Parse {
            path: path.to_path_buf(),
            source,
        }),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(PkgConfig::default()),
        Err(source) => Err(ConfigError::Read {
            path: path.to_path_buf(),
            source,
        }),
    }
}

/// Resolve the registry path from configuration, expanding `~` to `$HOME`.
///
/// Falls back to `$HOME/.hew/packages` when no override is configured.
#[must_use]
pub fn registry_path(config: &PkgConfig) -> PathBuf {
    if let Some(reg) = &config.registry {
        if let Some(p) = &reg.path {
            return expand_tilde(p);
        }
    }
    default_registry_path()
}

/// Return the path to `~/.hew/config.toml`.
fn config_path() -> PathBuf {
    crate::paths::hew_home().join("config.toml")
}

/// Return the default registry path (`$HOME/.hew/packages`).
fn default_registry_path() -> PathBuf {
    crate::paths::hew_home().join("packages")
}

/// Return the path to the local package index cache (`$HOME/.hew/index/`).
#[must_use]
pub fn local_index_path() -> PathBuf {
    crate::paths::hew_home().join("index")
}

/// Expand a leading `~` or `~/` to the user's home directory.
fn expand_tilde(path: &str) -> PathBuf {
    if let Some(rest) = path.strip_prefix("~/") {
        home_dir().join(rest)
    } else if path == "~" {
        home_dir()
    } else {
        PathBuf::from(path)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn load_config_returns_default_when_missing() {
        let dir = tempfile::tempdir().expect("tempdir");
        let config = load_config_from_path(&dir.path().join("config.toml"))
            .expect("missing config defaults");
        assert!(config.defaults.is_none());
        assert!(config.registry.is_none());
    }

    #[test]
    fn load_config_reports_parse_error_with_path() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("config.toml");
        std::fs::write(&path, "[defaults\nauthor = \"Alice\"\n").expect("write config");

        let error = load_config_from_path(&path).expect_err("malformed config should fail");
        let message = error.to_string();

        assert!(message.contains(path.to_string_lossy().as_ref()));
        assert!(message.contains("expected a valid TOML Hew package-manager config"));
    }

    #[test]
    fn load_config_parses_valid_file() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("config.toml");
        std::fs::write(&path, "[defaults]\nauthor = \"Alice\"\nlicense = \"MIT\"\n")
            .expect("write config");

        let config = load_config_from_path(&path).expect("valid config should parse");
        let defaults = config.defaults.expect("defaults should exist");

        assert_eq!(defaults.author.as_deref(), Some("Alice"));
        assert_eq!(defaults.license.as_deref(), Some("MIT"));
    }

    #[test]
    fn parse_full_config() {
        let toml_str = r#"
[defaults]
author = "Alice"
license = "MIT"

[registry]
path = "/custom/packages"
"#;
        let config: PkgConfig = toml::from_str(toml_str).unwrap();
        let defaults = config.defaults.unwrap();
        assert_eq!(defaults.author.as_deref(), Some("Alice"));
        assert_eq!(defaults.license.as_deref(), Some("MIT"));
        let reg = config.registry.unwrap();
        assert_eq!(reg.path.as_deref(), Some("/custom/packages"));
    }

    #[test]
    fn parse_partial_config() {
        let toml_str = "[defaults]\nauthor = \"Bob\"\n";
        let config: PkgConfig = toml::from_str(toml_str).unwrap();
        let defaults = config.defaults.unwrap();
        assert_eq!(defaults.author.as_deref(), Some("Bob"));
        assert!(defaults.license.is_none());
        assert!(config.registry.is_none());
    }

    #[test]
    fn wire_name_modes_are_explicit_and_unknown_modes_fail() {
        let config: PkgConfig = toml::from_str(
            r#"
[registry]
wire-names = "slash"
fallback-api = "https://mirror.example/api/v1"
fallback-wire-names = "dotted"
[registries.internal]
index = "https://git.example/index"
api = "https://registry.example/api/v1"
wire-names = "slash"
"#,
        )
        .unwrap();
        let primary = config.registry.unwrap();
        assert_eq!(primary.wire_names, Some(WireNames::Slash));
        assert_eq!(primary.fallback_wire_names, Some(WireNames::Dotted));
        assert_eq!(
            config.registries.unwrap()["internal"].wire_names,
            Some(WireNames::Slash)
        );
        assert!(toml::from_str::<PkgConfig>("[registry]\nwire-names = 'automatic'\n").is_err());
    }

    #[test]
    fn parse_empty_config() {
        let config: PkgConfig = toml::from_str("").unwrap();
        assert!(config.defaults.is_none());
        assert!(config.registry.is_none());
    }

    #[test]
    fn registry_path_uses_override() {
        let config = PkgConfig {
            defaults: None,
            registry: Some(RegistryConfig {
                path: Some("/my/registry".to_string()),
                ..Default::default()
            }),
            registries: None,
        };
        assert_eq!(registry_path(&config), PathBuf::from("/my/registry"));
    }

    #[test]
    fn registry_path_falls_back_to_default() {
        let config = PkgConfig::default();
        let path = registry_path(&config);
        assert!(path.ends_with(PathBuf::from(".hew").join("packages")));
    }

    #[test]
    fn expand_tilde_expands_home() {
        let expanded = expand_tilde("~/foo/bar");
        // Should not start with ~ anymore.
        assert!(!expanded.to_string_lossy().starts_with('~'));
        assert!(expanded.to_string_lossy().ends_with("foo/bar"));
    }

    #[test]
    fn expand_tilde_absolute_unchanged() {
        let expanded = expand_tilde("/absolute/path");
        assert_eq!(expanded, PathBuf::from("/absolute/path"));
    }

    #[test]
    fn parse_config_with_registries() {
        let toml_str = r#"
[defaults]
author = "Alice"

[registries.internal]
index = "https://github.com/acme/hew-index"
api = "https://hew.acme.internal/api/v1"

[registries.staging]
index = "https://github.com/acme/hew-index-staging"
api = "https://hew-staging.acme.internal/api/v1"
"#;
        let config: PkgConfig = toml::from_str(toml_str).unwrap();
        let regs = config.registries.unwrap();
        assert_eq!(regs.len(), 2);
        assert_eq!(regs["internal"].api, "https://hew.acme.internal/api/v1");
        assert_eq!(
            regs["staging"].index,
            "https://github.com/acme/hew-index-staging"
        );
    }

    #[test]
    fn get_named_registry_returns_none_when_missing() {
        let config = PkgConfig::default();
        assert!(get_named_registry(&config, "internal").is_none());
    }

    #[test]
    fn parse_config_with_fallback_api() {
        let toml_str = r#"
[registry]
fallback-api = "https://mirror.example.com/api/v1"
"#;
        let config: PkgConfig = toml::from_str(toml_str).unwrap();
        let reg = config.registry.unwrap();
        assert_eq!(
            reg.fallback_api.as_deref(),
            Some("https://mirror.example.com/api/v1")
        );
    }

    #[test]
    fn the_official_registry_is_known_by_its_host() {
        for api in [
            DEFAULT_REGISTRY_API,
            "https://mirror.hewpkg.com/api/v1",
            "http://registry.hewpkg.com/api/v1/",
            "https://REGISTRY.hewpkg.com.:443/api/v1",
            "https://name@registry.hewpkg.com/api//v1",
        ] {
            assert!(is_official(api), "{api}");
        }
        for api in [
            "https://hewpkg.com/api/v1",
            "https://registry.hewpkg.com.example/api/v1",
            "https://registry.example/registry.hewpkg.com",
            "registry.hewpkg.com",
        ] {
            assert!(!is_official(api), "{api}");
        }
    }

    #[test]
    fn signing_keys_belong_to_the_registry_and_not_to_its_name() {
        let config: PkgConfig = toml::from_str(
            r#"
            [registries.one]
            index = ""
            api = "https://registry.example/api/v1"
            signing-keys = ["SHA256:a", "SHA256:b"]
            [registries.two]
            index = ""
            api = "https://REGISTRY.example/api/v1/"
            [registries.three]
            index = ""
            api = "https://registry.example/api/v1"
            signing-keys = ["SHA256:b", "SHA256:c"]
            [registries.other]
            index = ""
            api = "https://other.example/api/v1"
            "#,
        )
        .unwrap();
        assert_eq!(
            config.signing_keys("https://registry.example/api/v1"),
            Some(vec!["SHA256:b".to_string()])
        );
        assert_eq!(config.signing_keys("https://other.example/api/v1"), None);
    }

    #[test]
    fn registry_identity_normalizes_primary_api_url() {
        assert_eq!(
            registry_identity(" HTTPS://Registry.Example.COM/api/v1/// "),
            "https://registry.example.com/api/v1"
        );
    }
}
