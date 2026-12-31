//! Signing keys for package publishing.
//!
//! Hew signs with ML-DSA-65 and Ed25519 together; [`crate::trust`] says what
//! it signs. Keys are stored in `~/.hew/keys/`.

use std::fmt;
use std::path::{Path, PathBuf};

use base64::engine::general_purpose::STANDARD as BASE64;
use base64::Engine as _;
use hew_signature::{PublicKey, SigningKey, SECRET_KEY_LEN};
use sha2::{Digest, Sha256};

/// Errors from key management and signing operations.
#[derive(Debug)]
pub enum SignError {
    /// An I/O error occurred.
    Io(std::io::Error),
    /// A key could not be decoded.
    InvalidKey(String),
    /// Signature verification failed.
    BadSignature,
    /// No signing key is configured.
    NoKey,
    /// The only key is an Ed25519 one, made before Hew 0.16.
    Ed25519Only(PathBuf),
    /// The system could not supply randomness.
    Random(hew_signature::SignError),
}

impl fmt::Display for SignError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "signing I/O error: {e}"),
            Self::InvalidKey(msg) => write!(f, "invalid key: {msg}"),
            Self::BadSignature => write!(f, "signature verification failed"),
            Self::NoKey => write!(f, "no signing key found; run `hew pkg key generate`"),
            Self::Ed25519Only(path) => write!(
                f,
                "{} is an Ed25519 key, and Hew now signs with ML-DSA-65 and Ed25519 together; \
                 run `hew pkg key generate` to make a new key",
                path.display()
            ),
            Self::Random(e) => write!(f, "cannot sign: {e}"),
        }
    }
}

impl std::error::Error for SignError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(e) => Some(e),
            Self::Random(e) => Some(e),
            Self::InvalidKey(_) | Self::BadSignature | Self::NoKey | Self::Ed25519Only(_) => None,
        }
    }
}

impl From<std::io::Error> for SignError {
    fn from(e: std::io::Error) -> Self {
        Self::Io(e)
    }
}

/// The `key_type` of the keys Hew signs with, and the prefix of their signatures.
pub const KEY_TYPE: &str = "mldsa65-ed25519";

/// An ML-DSA-65 and Ed25519 keypair for signing packages.
#[derive(Debug)]
pub struct KeyPair {
    signing: SigningKey,
}

impl KeyPair {
    /// Generate a new random keypair.
    ///
    /// # Errors
    ///
    /// Returns [`SignError::Random`] if the system cannot supply randomness.
    pub fn generate() -> Result<Self, SignError> {
        SigningKey::generate()
            .map(|signing| Self { signing })
            .map_err(SignError::Random)
    }

    /// Load a keypair from [`Self::secret_key_bytes`].
    ///
    /// # Errors
    ///
    /// Returns [`SignError::InvalidKey`] if the length is wrong.
    pub fn from_secret_bytes(bytes: &[u8]) -> Result<Self, SignError> {
        let secret: &[u8; SECRET_KEY_LEN] = bytes.try_into().map_err(|_| {
            SignError::InvalidKey(format!(
                "expected {SECRET_KEY_LEN} bytes, got {}",
                bytes.len()
            ))
        })?;
        Ok(Self {
            signing: SigningKey::from_secret(secret),
        })
    }

    /// Return the public key bytes: ML-DSA-65, then Ed25519.
    #[must_use]
    pub fn public_key_bytes(&self) -> &[u8] {
        self.signing.public().as_bytes()
    }

    /// Return the public key as a base64 string.
    #[must_use]
    pub fn public_key_base64(&self) -> String {
        BASE64.encode(self.public_key_bytes())
    }

    /// Return the secret key bytes.
    #[must_use]
    pub fn secret_key_bytes(&self) -> &[u8; SECRET_KEY_LEN] {
        self.signing.secret()
    }

    /// Compute the SHA-256 fingerprint of the public key.
    ///
    /// Returns a string like `"SHA256:xYzAbCdEf..."`.
    #[must_use]
    pub fn fingerprint(&self) -> String {
        compute_fingerprint(self.public_key_bytes())
    }

    /// Sign a message for `context`, returning `"mldsa65-ed25519:{base64}"`.
    ///
    /// # Errors
    ///
    /// Returns [`SignError::Random`] if the system cannot supply randomness.
    pub fn sign(&self, context: &str, message: &str) -> Result<String, SignError> {
        let signature = self
            .signing
            .sign(context.as_bytes(), message.as_bytes())
            .map_err(SignError::Random)?;
        Ok(format!("{KEY_TYPE}:{}", BASE64.encode(signature)))
    }
}

/// Compute the SHA-256 fingerprint of a public key.
///
/// Returns `"SHA256:{base64}"`.
#[must_use]
pub fn compute_fingerprint(public_key_bytes: &[u8]) -> String {
    let hash = Sha256::digest(public_key_bytes);
    let b64 = base64::engine::general_purpose::STANDARD_NO_PAD.encode(hash);
    format!("SHA256:{b64}")
}

/// Verify a signature from [`KeyPair::sign`].
///
/// # Errors
///
/// Returns [`SignError::InvalidKey`] if the public key or the spelling of the
/// signature is invalid, [`SignError::BadSignature`] if it doesn't match.
pub fn verify(
    context: &str,
    message: &str,
    signature: &str,
    public_key_bytes: &[u8],
) -> Result<(), SignError> {
    let key =
        PublicKey::try_from(public_key_bytes).map_err(|e| SignError::InvalidKey(e.to_string()))?;
    let signature = signature
        .strip_prefix(KEY_TYPE)
        .and_then(|rest| rest.strip_prefix(':'))
        .ok_or_else(|| SignError::InvalidKey(format!("expected a {KEY_TYPE} signature")))?;
    let signature = BASE64
        .decode(signature)
        .map_err(|e| SignError::InvalidKey(format!("bad signature base64: {e}")))?;
    if key.verify(context.as_bytes(), message.as_bytes(), &signature) {
        Ok(())
    } else {
        Err(SignError::BadSignature)
    }
}

/// Verify an Ed25519 signature, which publishers made before Hew 0.16.
///
/// - `signature`: hex-encoded signature (with or without `"ed25519:"` prefix)
///
/// # Errors
///
/// Returns [`SignError::InvalidKey`] if the public key is invalid,
/// [`SignError::BadSignature`] if the signature is invalid or doesn't match.
pub fn verify_ed25519(
    message: &[u8],
    signature: &str,
    public_key_bytes: &[u8; 32],
) -> Result<(), SignError> {
    let sig_hex = signature.strip_prefix("ed25519:").unwrap_or(signature);
    let sig_arr = decode_hex(sig_hex)
        .ok_or_else(|| SignError::InvalidKey("signature must be 64 bytes of hex".to_string()))?;
    let sig = ed25519_dalek::Signature::from_bytes(&sig_arr);
    let vk = ed25519_dalek::VerifyingKey::from_bytes(public_key_bytes)
        .map_err(|e| SignError::InvalidKey(format!("bad public key: {e}")))?;
    if vk.is_weak() {
        return Err(SignError::InvalidKey("weak public key".to_string()));
    }
    vk.verify_strict(message, &sig)
        .map_err(|_| SignError::BadSignature)
}

fn decode_hex(text: &str) -> Option<[u8; 64]> {
    let (pairs, []) = text.as_bytes().as_chunks::<2>() else {
        return None;
    };
    let digit = |byte: u8| char::from(byte).to_digit(16);
    let bytes: Option<Vec<u8>> = pairs
        .iter()
        .map(|&[high, low]| u8::try_from(digit(high)? * 16 + digit(low)?).ok())
        .collect();
    bytes?.try_into().ok()
}

/// Overwrite sensitive bytes in place so the compiler does not elide the wipe.
pub(crate) fn zeroize_bytes(bytes: &mut [u8]) {
    for byte in bytes {
        // SAFETY: `byte` is a valid, uniquely borrowed mutable reference.
        unsafe { std::ptr::write_volatile(byte, 0) };
    }
    std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);
}

/// Zeroize the backing buffer of a `String` and leave it empty.
pub(crate) fn zeroize_string(text: &mut String) {
    let mut bytes = std::mem::take(text).into_bytes();
    zeroize_bytes(&mut bytes);
}

/// Open a secret file without following symlinks or reparse points, verifying
/// it is a regular disk file. On Unix, when `strict_mode` is true, group- or
/// world-accessible files are rejected; otherwise a warning is printed to
/// stderr. Windows treats a file that others may read the same way, except that
/// one owned by the current user is restricted to them first: Hew up to 0.14
/// wrote its files with the permissions of their directory.
pub(crate) fn read_secret_file(path: &Path, strict_mode: bool) -> std::io::Result<String> {
    use std::io::Read as _;

    #[cfg(windows)]
    let mut file = crate::atomic_fs::open_secret_file_windows(path, strict_mode)?;
    #[cfg(not(windows))]
    let mut file = {
        let mut options = std::fs::OpenOptions::new();
        options.read(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt as _;
            options.custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC);
        }
        if path.is_symlink() {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                format!(
                    "secret file `{}` is a symbolic link; put the file itself there",
                    path.display()
                ),
            ));
        }
        let file = options.open(path)?;
        let metadata = file.metadata()?;
        if !metadata.is_file() {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                format!("secret file `{}` is not a regular file", path.display()),
            ));
        }
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt as _;
            let mode = metadata.permissions().mode() & 0o777;
            if mode & 0o077 != 0 {
                if strict_mode {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::PermissionDenied,
                        format!(
                            "secret file `{}` has overly permissive mode {mode:04o}; run `chmod 600` on it",
                            path.display()
                        ),
                    ));
                }
                eprintln!(
                    "warning: secret file `{}` has overly permissive mode {mode:04o}; run `chmod 600` on it",
                    path.display()
                );
            }
        }
        file
    };
    let mut contents = String::new();
    file.read_to_string(&mut contents)?;
    Ok(contents)
}

// ── Key storage ─────────────────────────────────────────────────────────────

/// The secret key's file name in the key directory.
pub const KEY_FILE: &str = "id_mldsa65_ed25519";
/// The public key's file name in the key directory.
pub const PUBLIC_KEY_FILE: &str = "id_mldsa65_ed25519.pub";
/// The secret key file that Hew used before 0.16.
const ED25519_KEY_FILE: &str = "id_ed25519";

/// Return the default key directory (`~/.hew/keys/`).
#[must_use]
pub fn default_key_dir() -> PathBuf {
    crate::paths::hew_home().join("keys")
}

/// Save a keypair to the key directory.
///
/// Creates [`KEY_FILE`] (secret, mode 0600) and [`PUBLIC_KEY_FILE`], both base64.
///
/// # Errors
///
/// Returns [`SignError::Io`] if the files cannot be written.
pub fn save_keypair(dir: &Path, keypair: &KeyPair) -> Result<(), SignError> {
    std::fs::create_dir_all(dir)?;

    let secret_path = dir.join(KEY_FILE);
    let mut secret_b64 = BASE64.encode(keypair.secret_key_bytes());
    let written = crate::atomic_fs::write_atomic(&secret_path, secret_b64.as_bytes(), 0o600);
    zeroize_string(&mut secret_b64);
    written?;

    let pub_path = dir.join(PUBLIC_KEY_FILE);
    let public_key = keypair.public_key_base64();
    crate::atomic_fs::write_atomic(&pub_path, public_key.as_bytes(), 0o644)?;

    Ok(())
}

/// Load a keypair from the key directory.
///
/// # Errors
///
/// Returns [`SignError::NoKey`] if no key exists, [`SignError::Ed25519Only`]
/// if only an older key does, and [`SignError::InvalidKey`] if the key file is
/// malformed or does not match its public key.
pub fn load_keypair(dir: &Path) -> Result<KeyPair, SignError> {
    let secret_path = dir.join(KEY_FILE);
    if !secret_path.exists() {
        let old = dir.join(ED25519_KEY_FILE);
        return Err(if old.exists() {
            SignError::Ed25519Only(old)
        } else {
            SignError::NoKey
        });
    }
    let mut secret_b64 = read_secret_file(&secret_path, true)?;
    let decoded = BASE64.decode(secret_b64.trim());
    zeroize_string(&mut secret_b64);
    let mut secret =
        decoded.map_err(|e| SignError::InvalidKey(format!("{}: {e}", secret_path.display())))?;
    let keypair = KeyPair::from_secret_bytes(&secret);
    zeroize_bytes(&mut secret);
    let keypair = keypair?;
    // Every 64 bytes are a key, so only the public key shows a damaged file.
    match std::fs::read_to_string(dir.join(PUBLIC_KEY_FILE)) {
        Ok(public) if public.trim() != keypair.public_key_base64() => {
            Err(SignError::InvalidKey(format!(
                "{} does not match {PUBLIC_KEY_FILE} beside it",
                secret_path.display()
            )))
        }
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e.into()),
        _ => Ok(keypair),
    }
}

#[cfg(test)]
#[path = "../tests/support/ed25519_key.rs"]
pub(crate) mod ed25519_key;

#[cfg(test)]
mod tests {
    use super::*;

    const CONTEXT: &str = "hew.test";

    #[test]
    fn a_signature_holds_for_its_key_context_and_message_only() {
        let key = KeyPair::generate().unwrap();
        let signature = key.sign(CONTEXT, "hello").unwrap();
        verify(CONTEXT, "hello", &signature, key.public_key_bytes()).unwrap();

        let other = KeyPair::generate().unwrap();
        for (context, message, public) in [
            ("hew.other", "hello", &key),
            (CONTEXT, "goodbye", &key),
            (CONTEXT, "hello", &other),
        ] {
            let result = verify(context, message, &signature, public.public_key_bytes());
            assert!(matches!(result, Err(SignError::BadSignature)));
        }
    }

    #[test]
    fn a_signature_must_name_the_algorithm_of_the_key() {
        let key = KeyPair::generate().unwrap();
        let signature = key.sign(CONTEXT, "hello").unwrap();
        let (_, encoded) = signature.split_once(':').unwrap();
        for spelling in [
            String::new(),
            encoded.to_string(),
            format!("ed25519:{encoded}"),
            format!("{KEY_TYPE}:{}", &encoded[..encoded.len() - 4]),
        ] {
            assert!(verify(CONTEXT, "hello", &spelling, key.public_key_bytes()).is_err());
        }
        assert!(verify(CONTEXT, "hello", &signature, &key.public_key_bytes()[..32]).is_err());
    }

    #[test]
    fn ed25519_signatures_still_verify() {
        // RFC 8032, section 7.1, test 2.
        let public = [
            0x3d, 0x40, 0x17, 0xc3, 0xe8, 0x43, 0x89, 0x5a, 0x92, 0xb7, 0x0a, 0xa7, 0x4d, 0x1b,
            0x7e, 0xbc, 0x9c, 0x98, 0x2c, 0xcf, 0x2e, 0xc4, 0x96, 0x8c, 0xc0, 0xcd, 0x55, 0xf1,
            0x2a, 0xf4, 0x66, 0x0c,
        ];
        let signature = "92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da\
                         085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302aeeb00d291612bb0c00";
        verify_ed25519(b"\x72", signature, &public).unwrap();
        verify_ed25519(b"\x72", &format!("ed25519:{signature}"), &public).unwrap();
        assert!(matches!(
            verify_ed25519(b"\x73", signature, &public),
            Err(SignError::BadSignature)
        ));
        for malformed in ["", "é", &signature[1..], &signature[2..]] {
            assert!(verify_ed25519(b"\x72", malformed, &public).is_err());
        }
    }

    #[test]
    fn a_saved_key_loads_and_a_damaged_one_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let key = KeyPair::generate().unwrap();
        save_keypair(dir.path(), &key).unwrap();
        let loaded = load_keypair(dir.path()).unwrap();
        assert_eq!(loaded.fingerprint(), key.fingerprint());

        let mut secret = *key.secret_key_bytes();
        secret[0] ^= 1;
        std::fs::write(dir.path().join(KEY_FILE), BASE64.encode(secret)).unwrap();
        let error = load_keypair(dir.path()).unwrap_err().to_string();
        assert!(error.contains("does not match"), "{error}");

        std::fs::write(dir.path().join(KEY_FILE), BASE64.encode(&secret[..32])).unwrap();
        assert!(load_keypair(dir.path()).is_err());
    }

    #[test]
    fn a_missing_key_and_an_old_one_say_what_to_run() {
        let dir = tempfile::tempdir().unwrap();
        assert!(matches!(load_keypair(dir.path()), Err(SignError::NoKey)));

        std::fs::write(dir.path().join(ED25519_KEY_FILE), "old").unwrap();
        let error = load_keypair(dir.path()).unwrap_err().to_string();
        assert!(error.contains("is an Ed25519 key"), "{error}");
        assert!(error.contains("hew pkg key generate"), "{error}");
    }

    #[test]
    fn verify_rejects_weak_public_key() {
        // Canonical encoding of the Ed25519 identity point (order 1, weak key).
        let mut identity = [0u8; 32];
        identity[0] = 1;
        let fake_sig = format!("ed25519:{}", "00".repeat(64));
        let err = verify_ed25519(b"msg", &fake_sig, &identity).unwrap_err();
        assert!(matches!(err, SignError::InvalidKey(msg) if msg.contains("weak")));
    }

    #[cfg(windows)]
    #[test]
    fn a_key_with_its_directorys_permissions_is_restricted_and_used() {
        let dir = tempfile::tempdir().unwrap();
        let keypair = KeyPair::generate().unwrap();
        save_keypair(dir.path(), &keypair).unwrap();
        let secret_path = dir.path().join(KEY_FILE);
        let secret = std::fs::read(&secret_path).unwrap();
        // A copied file gets its permissions this way.
        std::fs::remove_file(&secret_path).unwrap();
        std::fs::write(&secret_path, &secret).unwrap();

        load_keypair(dir.path()).unwrap();
        assert_eq!(std::fs::read(&secret_path).unwrap(), secret);
        crate::atomic_fs::verify_owner_only_dacl(&std::fs::File::open(&secret_path).unwrap())
            .unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn load_keypair_rejects_symlink_and_permissive_mode() {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = tempfile::tempdir().unwrap();
        let kp = KeyPair::generate().unwrap();
        save_keypair(dir.path(), &kp).unwrap();

        let secret_path = dir.path().join(KEY_FILE);
        std::fs::set_permissions(&secret_path, std::fs::Permissions::from_mode(0o644)).unwrap();
        let err = load_keypair(dir.path()).unwrap_err();
        assert!(
            matches!(err, SignError::Io(e) if e.kind() == std::io::ErrorKind::PermissionDenied)
        );

        let link_dir = tempfile::tempdir().unwrap();
        std::os::unix::fs::symlink(&secret_path, link_dir.path().join(KEY_FILE)).unwrap();
        let err = load_keypair(link_dir.path()).unwrap_err();
        assert!(matches!(err, SignError::Io(_)));
    }
}
