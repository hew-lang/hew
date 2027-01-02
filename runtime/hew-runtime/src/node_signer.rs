//! A node's signing identity, independent of its transport credentials.
//!
//! Node and cluster authority keys sign with ML-DSA-65 and Ed25519 together
//! (see [`hew_signature`]), so a forged identity takes both algorithms.

use std::fmt;
use std::io;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

pub use hew_signature::{PublicKey, PUBLIC_KEY_LEN};
use hew_signature::{SigningKey, SECRET_KEY_LEN};
use sha2::{Digest, Sha256};
use zeroize::Zeroizing;

use crate::node_identity::{NodeId, NodeSessionLease};

const MAGIC_LEN: usize = 8;
const CHECK_LEN: usize = 32;
const FILE_LEN: usize = MAGIC_LEN + SECRET_KEY_LEN + CHECK_LEN;

/// One kind of key file: its magic, the secret key, then a checksum of the
/// magic and the public key.
pub(crate) struct KeyFile {
    magic: &'static [u8; MAGIC_LEN],
    /// Magic of the Ed25519-only file this kind replaced.
    ed25519_magic: &'static [u8; MAGIC_LEN],
    name: &'static str,
    /// How to replace an Ed25519-only file.
    renewal: &'static str,
}

const NODE_KEY: KeyFile = KeyFile {
    magic: b"HEW-ND02",
    ed25519_magic: b"HEW-ND01",
    name: "node signing key",
    renewal: "move it and its .hew-state journal away, then create and enrol a new key \
              with `hew node admit --authority AUTHORITY --key KEY --output ENROLMENT`",
};

pub(crate) const AUTHORITY_KEY: KeyFile = KeyFile {
    magic: b"HEW-CA02",
    ed25519_magic: b"HEW-CA01",
    name: "cluster authority key",
    renewal: "move it away, create a new authority with `hew node authority --key AUTHORITY`, \
              then enrol every node again",
};

impl KeyFile {
    fn checksum(&self, key: &SigningKey) -> [u8; CHECK_LEN] {
        Sha256::new()
            .chain_update(b"hew-signing-key-file-v1\0")
            .chain_update(self.magic)
            .chain_update(key.public().as_bytes())
            .finalize()
            .into()
    }

    fn encode(&self, key: &SigningKey) -> Zeroizing<Vec<u8>> {
        let mut bytes = Zeroizing::new(Vec::with_capacity(FILE_LEN));
        bytes.extend_from_slice(self.magic);
        bytes.extend_from_slice(key.secret());
        bytes.extend_from_slice(&self.checksum(key));
        bytes
    }

    fn decode(&self, bytes: &[u8]) -> io::Result<SigningKey> {
        let invalid = |message: String| io::Error::new(io::ErrorKind::InvalidData, message);
        if bytes.starts_with(self.ed25519_magic) {
            return Err(invalid(format!(
                "this {} holds only Ed25519 and Hew now signs with ML-DSA-65 as well: {}",
                self.name, self.renewal
            )));
        }
        let (secret, checksum) = bytes
            .strip_prefix(self.magic)
            .and_then(|body| body.split_first_chunk::<SECRET_KEY_LEN>())
            .filter(|(_, checksum)| checksum.len() == CHECK_LEN)
            .ok_or_else(|| invalid(format!("invalid {} file", self.name)))?;
        let key = SigningKey::from_secret(secret);
        if self.checksum(&key) != checksum {
            return Err(invalid(format!("corrupt {} file", self.name)));
        }
        Ok(key)
    }

    /// Load an owner-only key file.
    pub(crate) fn load(&self, path: &Path) -> io::Result<SigningKey> {
        self.decode(&crate::identity_file::load(path, FILE_LEN)?)
    }

    /// Load an owner-only key file or atomically create one on first use.
    pub(crate) fn load_or_create(&self, path: &Path) -> io::Result<SigningKey> {
        let bytes = crate::identity_file::load_or_create(
            path,
            FILE_LEN,
            || {
                let key = SigningKey::generate().map_err(io::Error::other)?;
                Ok(self.encode(&key))
            },
            |bytes| self.decode(bytes).map(drop),
        )?;
        self.decode(&bytes)
    }
}

/// Owns the node's private signing key. Share it through the node snapshot.
pub struct NodeSigner {
    key: SigningKey,
    ephemeral_available: AtomicBool,
}

impl fmt::Debug for NodeSigner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("NodeSigner")
            .field("node_id", &self.node_id())
            .finish_non_exhaustive()
    }
}

impl NodeSigner {
    /// Load an owner-only identity or atomically create one on first use.
    ///
    /// # Errors
    /// Returns an error for insecure storage, corrupt key material, failed
    /// entropy collection, or failure to publish the complete key.
    pub fn load_or_create(path: &Path) -> io::Result<Self> {
        Ok(Self {
            key: NODE_KEY.load_or_create(path)?,
            ephemeral_available: AtomicBool::new(false),
        })
    }

    /// Generate a new process-local identity using the operating system's RNG.
    ///
    /// # Errors
    /// Returns an error when the operating system cannot supply entropy.
    pub fn ephemeral() -> io::Result<Self> {
        Ok(Self {
            key: SigningKey::generate().map_err(io::Error::other)?,
            ephemeral_available: AtomicBool::new(true),
        })
    }

    /// Consume the only process incarnation available to a fresh signer.
    pub(crate) fn claim_ephemeral_session(&self) -> io::Result<NodeSessionLease> {
        if !self.ephemeral_available.swap(false, Ordering::AcqRel) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "a journal-free start requires a fresh ephemeral node signer",
            ));
        }
        Ok(NodeSessionLease::ephemeral(self.node_id()))
    }

    /// Public key for cluster enrolment and peer verification.
    #[must_use]
    pub fn public(&self) -> PublicKey {
        self.key.public().clone()
    }

    /// Stable identity derived from this node's signing key.
    #[must_use]
    pub fn node_id(&self) -> NodeId {
        NodeId::from_signer(self.key.public())
    }

    /// Sign a protocol transcript for one `context`.
    ///
    /// # Errors
    /// Returns an error when the operating system cannot supply entropy.
    pub(crate) fn sign(&self, context: &[u8], message: &[u8]) -> io::Result<Vec<u8>> {
        self.key
            .sign(context, message)
            .map(Vec::from)
            .map_err(io::Error::other)
    }
}

/// A fixed public key for tests that only compare credentials.
#[cfg(any(test, feature = "fuzzing"))]
pub(crate) fn test_public(byte: u8) -> PublicKey {
    SigningKey::from_secret(&[byte; SECRET_KEY_LEN])
        .public()
        .clone()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::node_identity::SessionJournalError;

    #[test]
    fn fresh_signers_have_distinct_single_incarnations() {
        let a = NodeSigner::ephemeral().unwrap();
        let b = NodeSigner::ephemeral().unwrap();
        assert_ne!(a.node_id(), b.node_id());
        let lease = a.claim_ephemeral_session().unwrap();
        assert_eq!(lease.node_id(), a.node_id());
        assert_eq!(lease.incarnation(), 1);
        assert!(lease.journal_path().is_none());
        assert!(a.claim_ephemeral_session().is_err());
        drop(lease);
        assert!(a.claim_ephemeral_session().is_err());
        let proof = a.sign(b"test", b"session one").unwrap();
        assert!(a.public().verify(b"test", b"session one", &proof));
        assert!(!b.public().verify(b"test", b"session one", &proof));
    }

    #[test]
    fn persistent_signer_restarts_with_an_exclusive_new_incarnation() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("node.key");
        let first = NodeSigner::load_or_create(&path).unwrap();
        assert!(first.claim_ephemeral_session().is_err());
        let lease = NodeSessionLease::acquire(&path, first.node_id()).unwrap();
        let reloaded = NodeSigner::load_or_create(&path).unwrap();
        assert_eq!(first.node_id(), reloaded.node_id());
        assert!(matches!(
            NodeSessionLease::acquire(&path, reloaded.node_id()),
            Err(SessionJournalError::InUse(_))
        ));
        let previous = lease.incarnation();
        drop(lease);
        let next = NodeSessionLease::acquire(&path, reloaded.node_id()).unwrap();
        assert_eq!(next.incarnation(), previous + 1);
        assert_eq!(next.node_id(), first.node_id());
    }

    #[test]
    fn corrupt_signer_is_refused_without_replacement() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("node.key");
        NodeSigner::load_or_create(&path).unwrap();
        let mut key = Zeroizing::new(std::fs::read(&path).unwrap());
        for offset in [0, MAGIC_LEN, MAGIC_LEN + 32, FILE_LEN - 1] {
            key[offset] ^= 1;
            std::fs::write(&path, &*key).unwrap();
            assert!(NodeSigner::load_or_create(&path).is_err());
            assert!(std::fs::read(&path).unwrap() == *key);
            key[offset] ^= 1;
        }
        key.pop();
        std::fs::write(&path, &*key).unwrap();
        assert!(NodeSigner::load_or_create(&path).is_err());
        assert!(std::fs::read(&path).unwrap() == *key);
    }

    #[test]
    fn ed25519_only_key_files_are_refused_with_the_way_to_replace_them() {
        let directory = tempfile::tempdir().unwrap();
        for (kind, length, fix) in [
            (NODE_KEY, 72, "hew node admit"),
            (AUTHORITY_KEY, 40, "hew node authority"),
        ] {
            let path = directory.path().join(kind.name);
            // Create through the hardened path, then store the old format.
            kind.load_or_create(&path).unwrap();
            let mut old = kind.ed25519_magic.to_vec();
            old.resize(length, 7);
            std::fs::write(&path, &old).unwrap();
            for result in [kind.load(&path), kind.load_or_create(&path)] {
                let error = result.unwrap_err().to_string();
                assert!(
                    error.contains("only Ed25519") && error.contains(fix),
                    "{error}"
                );
            }
            assert_eq!(std::fs::read(&path).unwrap(), old);
        }
    }

    #[test]
    fn a_node_key_is_not_an_authority_key() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("node.key");
        NodeSigner::load_or_create(&path).unwrap();
        assert!(AUTHORITY_KEY.load(&path).is_err());
        let mut relabelled = std::fs::read(&path).unwrap();
        relabelled[..MAGIC_LEN].copy_from_slice(AUTHORITY_KEY.magic);
        std::fs::write(&path, &relabelled).unwrap();
        assert!(AUTHORITY_KEY.load(&path).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn refuses_shared_files_links_and_special_files() {
        use std::os::unix::fs::{symlink, PermissionsExt};

        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("node.key");
        NodeSigner::load_or_create(&path).unwrap();
        let original = Zeroizing::new(std::fs::read(&path).unwrap());
        assert_eq!(
            std::fs::metadata(&path).unwrap().permissions().mode() & 0o777,
            0o600
        );
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o640)).unwrap();
        assert!(NodeSigner::load_or_create(&path).is_err());
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600)).unwrap();
        let alias = directory.path().join("linked.key");
        symlink(&path, &alias).unwrap();
        assert!(NodeSigner::load_or_create(&alias).is_err());
        let missing = directory.path().join("missing.key");
        let dangling = directory.path().join("dangling.key");
        symlink(&missing, &dangling).unwrap();
        assert!(NodeSigner::load_or_create(&dangling).is_err());
        assert!(!missing.exists());
        let fifo = directory.path().join("fifo.key");
        let name = std::ffi::CString::new(fifo.as_os_str().as_encoded_bytes()).unwrap();
        // SAFETY: name is a valid terminated path for a new FIFO inside the test directory.
        assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
        assert!(NodeSigner::load_or_create(&fifo).is_err());
        assert!(NodeSigner::load_or_create(directory.path()).is_err());
        assert!(std::fs::read(&path).unwrap() == *original);
    }

    #[cfg(windows)]
    #[test]
    fn refuses_a_valid_signer_with_a_null_dacl() {
        use std::os::windows::ffi::OsStrExt;
        use std::ptr;
        use windows_sys::Win32::Foundation::ERROR_SUCCESS;
        use windows_sys::Win32::Security::Authorization::{SetNamedSecurityInfoW, SE_FILE_OBJECT};
        use windows_sys::Win32::Security::{
            DACL_SECURITY_INFORMATION, PROTECTED_DACL_SECURITY_INFORMATION,
        };

        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("node.key");
        NodeSigner::load_or_create(&path).unwrap();
        // Reopening enforces the protected, owner-only DACL on the actual file handle.
        let original = crate::identity_file::load(&path, FILE_LEN).unwrap();
        let wide: Vec<u16> = path.as_os_str().encode_wide().chain([0]).collect();
        // SAFETY: wide is NUL-terminated. A null DACL deliberately makes the
        // test key world-readable without changing any of its bytes.
        let status = unsafe {
            SetNamedSecurityInfoW(
                wide.as_ptr(),
                SE_FILE_OBJECT,
                DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION,
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
            )
        };
        assert_eq!(status, ERROR_SUCCESS);
        assert!(NodeSigner::load_or_create(&path).is_err());
        assert!(std::fs::read(&path).unwrap() == *original);
    }
}
