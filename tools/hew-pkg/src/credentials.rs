//! Credentials management for the Hew package registry.
//!
//! Stores API tokens in `~/.hew/credentials.toml` (mode 0600).

use std::fmt;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

/// Stored credentials for a registry.
#[derive(Debug, Deserialize, Serialize)]
pub struct Credentials {
    /// Registry API token.
    pub token: String,
    /// GitHub username associated with this token.
    pub github_user: Option<String>,
}

impl Drop for Credentials {
    fn drop(&mut self) {
        crate::signing::zeroize_string(&mut self.token);
    }
}

/// Top-level credentials file.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct CredentialsFile {
    /// Default registry credentials.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub registry: Option<Credentials>,
    /// Named registry credentials.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub registries: Option<std::collections::BTreeMap<String, Credentials>>,
}

/// Errors from credential operations.
#[derive(Debug)]
pub enum CredentialError {
    Io(std::io::Error),
    Parse(String),
    NotLoggedIn,
}

impl fmt::Display for CredentialError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "credentials I/O error: {e}"),
            Self::Parse(msg) => write!(f, "invalid credentials file: {msg}"),
            Self::NotLoggedIn => write!(f, "not logged in; run `hew pkg login`"),
        }
    }
}

impl std::error::Error for CredentialError {}

impl From<std::io::Error> for CredentialError {
    fn from(e: std::io::Error) -> Self {
        Self::Io(e)
    }
}

/// Return the path to `~/.hew/credentials.toml`.
#[must_use]
pub fn credentials_path() -> PathBuf {
    crate::paths::hew_home().join("credentials.toml")
}

/// Load credentials from the file.
///
/// # Errors
///
/// Returns [`CredentialError::NotLoggedIn`] if no credentials file exists.
pub fn load_credentials(path: &Path) -> Result<CredentialsFile, CredentialError> {
    if !path.exists() {
        return Err(CredentialError::NotLoggedIn);
    }
    let mut text = crate::signing::read_secret_file(path, false)?;
    let parsed = toml::from_str(&text).map_err(|e| CredentialError::Parse(e.to_string()));
    crate::signing::zeroize_string(&mut text);
    parsed
}

/// Save credentials to the file with restricted permissions.
///
/// # Errors
///
/// Returns [`CredentialError::Io`] on I/O failures.
pub fn save_credentials(path: &Path, creds: &CredentialsFile) -> Result<(), CredentialError> {
    let mut content = toml::to_string(creds).map_err(|e| CredentialError::Parse(e.to_string()))?;
    let write_result = crate::atomic_fs::write_atomic(path, content.as_bytes(), 0o600);
    crate::signing::zeroize_string(&mut content);
    write_result?;
    Ok(())
}

/// Update the default registry credentials while preserving named registries.
///
/// # Errors
///
/// Returns [`CredentialError`] when the existing file cannot be parsed or the
/// updated credentials cannot be written.
pub fn update_default_credentials(
    path: &Path,
    credentials: Credentials,
) -> Result<(), CredentialError> {
    let mut existing = match load_credentials(path) {
        Ok(creds) => creds,
        Err(CredentialError::NotLoggedIn) => CredentialsFile::default(),
        Err(err) => return Err(err),
    };
    existing.registry = Some(credentials);
    save_credentials(path, &existing)
}

/// Get the API token for the default registry.
///
/// # Errors
///
/// Returns [`CredentialError::NotLoggedIn`] if no token is stored.
pub fn get_token(path: &Path) -> Result<String, CredentialError> {
    let creds = load_credentials(path)?;
    creds
        .registry
        .as_ref()
        .map(|r| r.token.clone())
        .ok_or(CredentialError::NotLoggedIn)
}

/// Get the API token for a named registry.
///
/// # Errors
///
/// Returns [`CredentialError::NotLoggedIn`] if no token is stored for this
/// registry.
pub fn get_named_token(path: &Path, name: &str) -> Result<String, CredentialError> {
    let creds = load_credentials(path)?;
    creds
        .registries
        .and_then(|regs| regs.get(name).map(|c| c.token.clone()))
        .ok_or(CredentialError::NotLoggedIn)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn save_and_load_roundtrip() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("credentials.toml");

        let creds = CredentialsFile {
            registry: Some(Credentials {
                token: "tok_abc123".to_string(),
                github_user: Some("alice".to_string()),
            }),
            registries: None,
        };

        save_credentials(&path, &creds).unwrap();
        let loaded = load_credentials(&path).unwrap();
        assert_eq!(loaded.registry.as_ref().unwrap().token, "tok_abc123");
    }

    #[test]
    fn get_token_returns_not_logged_in() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("credentials.toml");
        let result = get_token(&path);
        assert!(matches!(result, Err(CredentialError::NotLoggedIn)));
    }

    #[test]
    fn named_registry_tokens() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("credentials.toml");

        let mut regs = std::collections::BTreeMap::new();
        regs.insert(
            "internal".to_string(),
            Credentials {
                token: "tok_internal".to_string(),
                github_user: Some("bob".to_string()),
            },
        );

        let creds = CredentialsFile {
            registry: None,
            registries: Some(regs),
        };

        save_credentials(&path, &creds).unwrap();
        assert_eq!(get_named_token(&path, "internal").unwrap(), "tok_internal");
        assert!(matches!(
            get_named_token(&path, "other"),
            Err(CredentialError::NotLoggedIn)
        ));
    }

    #[test]
    fn update_default_credentials_preserves_named_tokens() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("credentials.toml");

        let mut registries = std::collections::BTreeMap::new();
        registries.insert(
            "internal".to_string(),
            Credentials {
                token: "tok_named".to_string(),
                github_user: Some("bob".to_string()),
            },
        );
        save_credentials(
            &path,
            &CredentialsFile {
                registry: Some(Credentials {
                    token: "tok_old".to_string(),
                    github_user: Some("alice".to_string()),
                }),
                registries: Some(registries),
            },
        )
        .unwrap();

        update_default_credentials(
            &path,
            Credentials {
                token: "tok_new".to_string(),
                github_user: Some("carol".to_string()),
            },
        )
        .unwrap();

        let loaded = load_credentials(&path).unwrap();
        assert_eq!(loaded.registry.as_ref().unwrap().token, "tok_new");
        assert_eq!(
            loaded.registries.as_ref().unwrap()["internal"].token,
            "tok_named"
        );
    }

    #[cfg(unix)]
    #[test]
    fn load_credentials_rejects_symlink() {
        let dir = tempfile::tempdir().unwrap();
        let real = dir.path().join("real.toml");
        save_credentials(
            &real,
            &CredentialsFile {
                registry: Some(Credentials {
                    token: "tok_secret".to_string(),
                    github_user: None,
                }),
                registries: None,
            },
        )
        .unwrap();
        let link = dir.path().join("credentials.toml");
        std::os::unix::fs::symlink(&real, &link).unwrap();
        assert!(matches!(
            load_credentials(&link),
            Err(CredentialError::Io(_))
        ));
    }
}
