//! A node's Ed25519 signing identity, independent of its transport credentials.

use std::fmt;
use std::io;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

use ed25519_dalek::{Signature, Signer, SigningKey, VerifyingKey};
use rand::{rngs::SysRng, TryRng};
use zeroize::Zeroizing;

use crate::node_identity::{NodeId, NodeSessionLease};

const MAGIC: &[u8; 8] = b"HEW-ND01";
const FILE_LEN: usize = MAGIC.len() + ed25519_dalek::KEYPAIR_LENGTH;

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
        let bytes = crate::identity_file::load_or_create(
            path,
            FILE_LEN,
            || {
                let signer = Self::ephemeral()?;
                let mut bytes = Zeroizing::new(Vec::with_capacity(FILE_LEN));
                bytes.extend_from_slice(MAGIC);
                bytes.extend_from_slice(signer.key.as_bytes());
                bytes.extend_from_slice(&signer.public());
                Ok(bytes)
            },
            |bytes| Self::decode(bytes).map(drop),
        )?;
        Self::decode(&bytes)
    }

    fn decode(bytes: &[u8]) -> io::Result<Self> {
        let pair = bytes
            .strip_prefix(MAGIC)
            .and_then(|bytes| bytes.try_into().ok())
            .ok_or_else(|| {
                io::Error::new(io::ErrorKind::InvalidData, "invalid node signing key file")
            })?;
        SigningKey::from_keypair_bytes(pair)
            .map(|key| Self {
                key,
                ephemeral_available: AtomicBool::new(false),
            })
            .map_err(|_| {
                io::Error::new(
                    io::ErrorKind::InvalidData,
                    "inconsistent node signing key pair",
                )
            })
    }

    /// Generate a new process-local identity using the operating system's RNG.
    ///
    /// # Errors
    /// Returns an error when the operating system cannot supply entropy.
    pub fn ephemeral() -> io::Result<Self> {
        let mut seed = Zeroizing::new([0_u8; 32]);
        SysRng
            .try_fill_bytes(&mut *seed)
            .map_err(io::Error::other)?;
        Ok(Self {
            key: SigningKey::from_bytes(&seed),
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

    /// Public Ed25519 key for cluster enrolment and peer verification.
    #[must_use]
    pub fn public(&self) -> [u8; 32] {
        self.key.verifying_key().to_bytes()
    }

    /// Stable identity derived from this node's signing key.
    #[must_use]
    pub fn node_id(&self) -> NodeId {
        NodeId::from_signer(&self.public())
    }

    /// Sign the caller's domain-separated protocol transcript.
    #[must_use]
    pub fn sign(&self, message: &[u8]) -> [u8; 64] {
        self.key.sign(message).to_bytes()
    }

    /// Check an Ed25519 proof over the exact protocol transcript.
    #[must_use]
    pub fn verify(public: &[u8; 32], message: &[u8], signature: &[u8]) -> bool {
        let (Ok(key), Ok(signature)) = (
            VerifyingKey::from_bytes(public),
            Signature::from_slice(signature),
        ) else {
            return false;
        };
        key.verify_strict(message, &signature).is_ok()
    }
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
        let proof = a.sign(b"session one");
        assert!(NodeSigner::verify(&a.public(), b"session one", &proof));
        assert!(!NodeSigner::verify(&b.public(), b"session one", &proof));
        assert!(!NodeSigner::verify(&a.public(), b"session two", &proof));
        assert!(!NodeSigner::verify(
            &a.public(),
            b"session one",
            &proof[..63]
        ));
        assert!(!NodeSigner::verify(&[0; 32], b"session one", &[0; 64]));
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
        for offset in [0, MAGIC.len(), FILE_LEN - 1] {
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
