//! Noise-protocol static-identity key management.
//!
//! Mints, persists, and loads the per-node Noise XX static keypair
//! (`Noise_XX_25519_ChaChaPoly_BLAKE2s`) that the tcp-noise transport pins for
//! its in-band `upgrade_noise` handshake. Key material is written owner-only
//! and zeroised on every exit path.

use std::ffi::{c_char, c_int};
#[cfg(test)]
use std::fs;
use std::io;
use std::ptr;

use snow::Builder;
use zeroize::{Zeroize, Zeroizing};

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------

const NOISE_PATTERN: &str = "Noise_XX_25519_ChaChaPoly_BLAKE2s";
const KEY_LEN: usize = 32;
const KEYPAIR_FILE_LEN: usize = crate::identity_file::NOISE_KEYFILE_LEN;
const _: () = assert!(KEY_LEN * 2 == KEYPAIR_FILE_LEN);
fn validate_keypair(bytes: &[u8]) -> io::Result<()> {
    use snow::resolvers::{CryptoResolver, DefaultResolver};
    if bytes.len() != KEYPAIR_FILE_LEN {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "noise keyfile has unexpected size",
        ));
    }
    let mut dh = DefaultResolver
        .resolve_dh(&snow::params::DHChoice::Curve25519)
        .ok_or_else(|| io::Error::other("Noise identity primitive unavailable"))?;
    dh.set(&bytes[KEY_LEN..]);
    if dh.pubkey() != &bytes[..KEY_LEN] {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "noise public/private key mismatch",
        ));
    }
    Ok(())
}

fn write_noise_key_file(path_str: &str, public: &[u8], private: &[u8]) -> io::Result<()> {
    let mut requested = Zeroizing::new(Vec::with_capacity(KEYPAIR_FILE_LEN));
    requested.extend_from_slice(public);
    requested.extend_from_slice(private);
    validate_keypair(&requested)?;
    let stored = crate::identity_file::load_or_create(
        std::path::Path::new(path_str),
        KEYPAIR_FILE_LEN,
        || Ok(requested.clone()),
        validate_keypair,
    )?;
    if *stored != *requested {
        return Err(io::Error::new(
            io::ErrorKind::AlreadyExists,
            "refusing to replace an existing identity",
        ));
    }
    Ok(())
}

/// Load (or, if absent, mint-and-persist) this node's stable Noise static
/// identity for the tcp-noise transport. The keyfile stores
/// `32-byte public || 32-byte private`, written owner-only. Cluster enrolment
/// binds the public key; persistence preserves its identity across restarts. An existing
/// file is loaded verbatim (never re-minted); a malformed/oversize file is
/// rejected fail-closed rather than silently replaced.
///
/// # Errors
///
/// Returns a diagnostic string if the keyfile cannot be read/written, has the
/// wrong size, or a fresh identity cannot be minted.
pub fn noise_identity_load_or_create(
    path: &std::path::Path,
) -> Result<crate::peer_binding::StableNoiseIdentity, String> {
    use crate::peer_binding::StableNoiseIdentity;
    let bytes = crate::identity_file::load_or_create(
        path,
        KEYPAIR_FILE_LEN,
        || {
            let builder = Builder::new(NOISE_PATTERN.parse().map_err(io::Error::other)?);
            let mut keypair = builder.generate_keypair().map_err(io::Error::other)?;
            let mut bytes = Zeroizing::new(Vec::with_capacity(KEYPAIR_FILE_LEN));
            bytes.extend_from_slice(&keypair.public);
            bytes.extend_from_slice(&keypair.private);
            keypair.private.zeroize();
            Ok(bytes)
        },
        validate_keypair,
    )
    .map_err(|error| {
        if crate::identity_file::starts_as_mesh_identity(path) {
            format!(
                "load_keys: {}: this is a QuicMesh node identity; a Tcp node needs its own, \
                 created with `hew node identity --transport tcp --key <new file>`",
                path.display()
            )
        } else {
            format!("load_keys: {}: {error}", path.display())
        }
    })?;
    let mut public = [0u8; KEY_LEN];
    let mut private = Zeroizing::new([0u8; KEY_LEN]);
    public.copy_from_slice(&bytes[..KEY_LEN]);
    private.copy_from_slice(&bytes[KEY_LEN..]);
    Ok(StableNoiseIdentity::from_raw(public, *private))
}

// ---------------------------------------------------------------------------
// Public C ABI — Noise static keypair generation and persistence
// ---------------------------------------------------------------------------

/// Generate a new X25519 static keypair for Noise XX.
///
/// # Safety
///
/// - `public_key_out` must point to at least 32 writable bytes.
/// - `private_key_out` must point to at least 32 writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_noise_keygen(
    public_key_out: *mut u8,
    private_key_out: *mut u8,
) -> c_int {
    cabi_guard!(public_key_out.is_null() || private_key_out.is_null(), -1);

    let Ok(pattern) = NOISE_PATTERN.parse() else {
        return -1;
    };
    let builder = Builder::new(pattern);
    let Ok(mut keypair) = builder.generate_keypair() else {
        return -1;
    };

    // SAFETY: pointers are validated non-null and caller guarantees writable
    // buffers of KEY_LEN bytes.
    unsafe {
        ptr::copy_nonoverlapping(keypair.public.as_ptr(), public_key_out, KEY_LEN);
        ptr::copy_nonoverlapping(keypair.private.as_ptr(), private_key_out, KEY_LEN);
    }
    keypair.private.zeroize();
    0
}

/// Persist a keypair (`32-byte public || 32-byte private`) without replacing
/// another identity. An existing owner-only file succeeds only for the same key.
///
/// # Safety
///
/// - `path` must be a valid null-terminated C string.
/// - `public_key` and `private_key` must each point to at least 32 readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_noise_key_save(
    path: *const c_char,
    public_key: *const u8,
    private_key: *const u8,
) -> c_int {
    cabi_guard!(
        path.is_null() || public_key.is_null() || private_key.is_null(),
        -1
    );

    // SAFETY: path was null-checked by cabi_guard above.
    let Some(path_str) = (unsafe { crate::util::cstr_to_str(&path, "hew_noise_key_save") }) else {
        return -1;
    };

    // SAFETY: pointers are validated non-null and caller guarantees KEY_LEN bytes.
    let public = unsafe { std::slice::from_raw_parts(public_key, KEY_LEN) };
    // SAFETY: pointers are validated non-null and caller guarantees KEY_LEN bytes.
    let private = unsafe { std::slice::from_raw_parts(private_key, KEY_LEN) };

    if write_noise_key_file(path_str, public, private).is_err() {
        return -1;
    }

    0
}

/// Load a Noise keypair from a raw 64-byte file.
///
/// # Safety
///
/// - `path` must be a valid null-terminated C string.
/// - `public_key_out` and `private_key_out` must each point to at least 32 writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_noise_key_load(
    path: *const c_char,
    public_key_out: *mut u8,
    private_key_out: *mut u8,
) -> c_int {
    cabi_guard!(
        path.is_null() || public_key_out.is_null() || private_key_out.is_null(),
        -1
    );

    // SAFETY: path was null-checked by cabi_guard above.
    let Some(path_str) = (unsafe { crate::util::cstr_to_str(&path, "hew_noise_key_load") }) else {
        return -1;
    };
    let Ok(mut bytes) =
        crate::identity_file::load(std::path::Path::new(path_str), KEYPAIR_FILE_LEN)
    else {
        return -1;
    };
    if validate_keypair(&bytes).is_err() {
        return -1;
    }

    // SAFETY: output pointers are validated non-null and caller guarantees
    // writable KEY_LEN-byte buffers.
    unsafe {
        ptr::copy_nonoverlapping(bytes.as_ptr(), public_key_out, KEY_LEN);
        ptr::copy_nonoverlapping(bytes.as_ptr().add(KEY_LEN), private_key_out, KEY_LEN);
    }
    bytes.zeroize();
    0
}

/// Generate a new Noise keypair.
///
/// Returns a pointer to a 64-byte heap allocation (`32-byte public || 32-byte
/// private`) from the sized-block allocator. The first [`KEY_LEN`] bytes are the public key
/// and the next [`KEY_LEN`] bytes are the private key.
///
/// # Safety
///
/// The caller must `free()` the returned pointer when done. The private key
/// portion should be zeroised before freeing if it is no longer needed.
///
/// Returns null if the pattern is invalid or keypair generation fails.
#[no_mangle]
pub unsafe extern "C" fn hew_noise_keypair_generate() -> *mut u8 {
    let Ok(params) = NOISE_PATTERN.parse() else {
        return ptr::null_mut();
    };
    let builder = Builder::new(params);
    let Ok(mut keypair) = builder.generate_keypair() else {
        return ptr::null_mut();
    };

    // Allocate space for both public and private keys.
    // SAFETY: malloc with a valid size.
    let buf = crate::mem::buf_try_alloc(KEYPAIR_FILE_LEN).cast::<u8>(); // ALLOCATOR-PAIRING: GlobalAlloc
    if buf.is_null() {
        keypair.private.zeroize();
        return ptr::null_mut();
    }
    // SAFETY: buf is freshly allocated with KEYPAIR_FILE_LEN bytes.
    unsafe {
        ptr::copy_nonoverlapping(keypair.public.as_ptr(), buf, KEY_LEN);
        ptr::copy_nonoverlapping(keypair.private.as_ptr(), buf.add(KEY_LEN), KEY_LEN);
    }
    keypair.private.zeroize();
    buf
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ffi::c_void;
    use std::ffi::CString;
    #[cfg(unix)]
    use std::os::unix::fs::PermissionsExt;
    use tempfile::tempdir;
    #[cfg(windows)]
    use windows_sys::Win32::Foundation::LocalFree;
    #[cfg(windows)]
    use windows_sys::Win32::Foundation::ERROR_SUCCESS;
    #[cfg(windows)]
    use windows_sys::Win32::Security::Authorization::SDDL_REVISION_1;
    #[cfg(windows)]
    use windows_sys::Win32::Security::Authorization::{
        ConvertSecurityDescriptorToStringSecurityDescriptorW, GetNamedSecurityInfoW, SE_FILE_OBJECT,
    };
    #[cfg(windows)]
    use windows_sys::Win32::Security::DACL_SECURITY_INFORMATION;

    #[cfg(windows)]
    struct LocalAllocString(*mut u16);

    #[cfg(windows)]
    impl Drop for LocalAllocString {
        fn drop(&mut self) {
            if !self.0.is_null() {
                // SAFETY: the pointer was allocated by a Windows security API.
                unsafe { LocalFree(self.0.cast()) };
            }
        }
    }

    #[cfg(windows)]
    struct LocalAllocDescriptor(*mut c_void);

    #[cfg(windows)]
    impl Drop for LocalAllocDescriptor {
        fn drop(&mut self) {
            if !self.0.is_null() {
                // SAFETY: the pointer was allocated by GetNamedSecurityInfoW.
                unsafe { LocalFree(self.0) };
            }
        }
    }

    #[cfg(windows)]
    fn key_file_dacl_sddl(path: &std::path::Path) -> String {
        let mut path_wide: Vec<u16> = path
            .as_os_str()
            .to_string_lossy()
            .encode_utf16()
            .chain(std::iter::once(0))
            .collect();
        let mut descriptor = ptr::null_mut();
        // SAFETY: path_wide is null-terminated and descriptor points to writable storage.
        let rc = unsafe {
            GetNamedSecurityInfoW(
                path_wide.as_mut_ptr(),
                SE_FILE_OBJECT,
                DACL_SECURITY_INFORMATION,
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
                &raw mut descriptor,
            )
        };
        assert_eq!(rc, ERROR_SUCCESS, "GetNamedSecurityInfoW failed: {rc}");
        let _descriptor = LocalAllocDescriptor(descriptor);

        let mut sddl_ptr = ptr::null_mut();
        let mut sddl_len = 0;
        // SAFETY: descriptor is valid and output pointers are writable.
        let ok = unsafe {
            ConvertSecurityDescriptorToStringSecurityDescriptorW(
                descriptor,
                SDDL_REVISION_1,
                DACL_SECURITY_INFORMATION,
                &raw mut sddl_ptr,
                &raw mut sddl_len,
            )
        };
        assert_ne!(
            ok, 0,
            "ConvertSecurityDescriptorToStringSecurityDescriptorW failed"
        );
        let _sddl = LocalAllocString(sddl_ptr);
        // SAFETY: sddl_ptr is valid for sddl_len UTF-16 code units on success.
        String::from_utf16_lossy(unsafe { std::slice::from_raw_parts(sddl_ptr, sddl_len as usize) })
    }

    #[cfg(windows)]
    fn assert_owner_only_key_acl(path: &std::path::Path) {
        let sddl = key_file_dacl_sddl(path);
        assert!(
            sddl.starts_with("D:P"),
            "key file DACL must be protected from inherited broad ACEs: {sddl}"
        );
        assert_eq!(
            sddl.matches('(').count(),
            1,
            "key file DACL must contain exactly one ACE: {sddl}"
        );
        for broad_sid in ["WD", "AU", "BU", "BG", "AN"] {
            assert!(
                !sddl.contains(broad_sid),
                "key file DACL must not grant broad SID {broad_sid}: {sddl}"
            );
        }
    }

    // -----------------------------------------------------------------------
    // Key generation
    // -----------------------------------------------------------------------

    #[test]
    fn noise_keygen_fills_public_and_private_keys() {
        let mut public = [0u8; KEY_LEN];
        let mut private = [0u8; KEY_LEN];

        // SAFETY: output buffers are valid and writable.
        let rc = unsafe { hew_noise_keygen(public.as_mut_ptr(), private.as_mut_ptr()) };
        assert_eq!(rc, 0);
        assert!(
            !public.iter().all(|&b| b == 0),
            "public key must not be all zeros"
        );
        assert!(
            !private.iter().all(|&b| b == 0),
            "private key must not be all zeros"
        );
    }

    #[test]
    fn noise_key_save_load_round_trip() {
        let mut public = [0u8; KEY_LEN];
        let mut private = [0u8; KEY_LEN];

        // SAFETY: output buffers are valid and writable.
        let rc = unsafe { hew_noise_keygen(public.as_mut_ptr(), private.as_mut_ptr()) };
        assert_eq!(rc, 0);

        let dir = tempdir().unwrap();
        let key_file = dir.path().join("noise.key");
        let path = CString::new(key_file.to_string_lossy().into_owned()).unwrap();

        // SAFETY: path and key pointers are valid.
        let save_rc =
            unsafe { hew_noise_key_save(path.as_ptr(), public.as_ptr(), private.as_ptr()) };
        assert_eq!(save_rc, 0);

        let on_disk = fs::read(&key_file).unwrap();
        assert_eq!(on_disk.len(), KEYPAIR_FILE_LEN);

        #[cfg(unix)]
        {
            let mode = fs::metadata(&key_file).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode, 0o600);
        }
        #[cfg(windows)]
        assert_owner_only_key_acl(&key_file);

        let mut loaded_public = [0u8; KEY_LEN];
        let mut loaded_private = [0u8; KEY_LEN];
        // SAFETY: path and output buffers are valid.
        let load_rc = unsafe {
            hew_noise_key_load(
                path.as_ptr(),
                loaded_public.as_mut_ptr(),
                loaded_private.as_mut_ptr(),
            )
        };
        assert_eq!(load_rc, 0);
        assert_eq!(loaded_public, public);
        assert_eq!(loaded_private, private);
    }

    /// A QUIC mesh identity handed to a TCP node is named as such, with the
    /// command that creates the right one.
    #[cfg(unix)]
    #[test]
    fn noise_identity_names_a_mesh_identity_file() {
        use std::os::unix::fs::OpenOptionsExt;
        let dir = tempdir().unwrap();
        let key_file = dir.path().join("mesh.key");
        let mut contents = crate::identity_file::MESH_KEYFILE_MAGIC.to_vec();
        contents.resize(600, 7);
        std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(&key_file)
            .and_then(|mut file| std::io::Write::write_all(&mut file, &contents))
            .unwrap();
        let error = noise_identity_load_or_create(&key_file).expect_err("a mesh key is refused");
        assert!(
            error.contains("this is a QuicMesh node identity")
                && error.contains("hew node identity --transport tcp"),
            "{error}"
        );
    }

    /// Issue #2652 D1: `noise_identity_load_or_create` mints a stable Noise
    /// identity on first call, persists it owner-only, and reloads the *same*
    /// public/private key on a second call — the property that makes the key
    /// stable across restarts. A corrupt/wrong-size
    /// file is rejected fail-closed rather than silently re-minted.
    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "One persisted identity covers racing publication and platform file refusals"
    )]
    fn noise_identity_load_or_create_persists_stable_identity() {
        let dir = tempdir().unwrap();
        let key_file = dir.path().join("noise_id.key");

        let barrier = std::sync::Arc::new(std::sync::Barrier::new(8));
        let creators: Vec<_> = (0..8)
            .map(|_| {
                let key_file = key_file.clone();
                let barrier = std::sync::Arc::clone(&barrier);
                std::thread::spawn(move || {
                    barrier.wait();
                    noise_identity_load_or_create(&key_file)
                        .expect("create or adopt stable identity")
                })
            })
            .collect();
        let identities: Vec<_> = creators
            .into_iter()
            .map(|thread| thread.join().unwrap())
            .collect();
        let first = identities[0].clone();
        assert!(identities
            .iter()
            .all(|identity| identity.public() == first.public()));
        assert!(key_file.exists(), "first call must persist the keyfile");
        assert_eq!(
            fs::read(&key_file).unwrap().len(),
            KEYPAIR_FILE_LEN,
            "keyfile is public || private"
        );
        #[cfg(unix)]
        {
            let mode = fs::metadata(&key_file).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode, 0o600, "private key material must be owner-only");
        }

        let second = noise_identity_load_or_create(&key_file).expect("reload stable identity");
        assert_eq!(
            first.public(),
            second.public(),
            "reload must yield the same stable public key (bindable across restarts)"
        );
        assert_eq!(
            first.private(),
            second.private(),
            "reload must yield the same private key"
        );

        let original = Zeroizing::new(fs::read(&key_file).unwrap());
        let mut mismatched = original.clone();
        mismatched[0] ^= 1;
        fs::write(&key_file, &mismatched).unwrap();
        assert!(noise_identity_load_or_create(&key_file)
            .unwrap_err()
            .contains("mismatch"));
        assert_eq!(fs::read(&key_file).unwrap(), *mismatched);
        fs::write(&key_file, &original).unwrap();
        let replacement = noise_identity_load_or_create(&dir.path().join("other.key")).unwrap();
        assert!(write_noise_key_file(
            key_file.to_str().unwrap(),
            &replacement.public(),
            &replacement.private()
        )
        .is_err());
        assert_eq!(fs::read(&key_file).unwrap(), *original);
        assert!(noise_identity_load_or_create(dir.path()).is_err());
        #[cfg(windows)]
        {
            use std::os::windows::ffi::OsStrExt;
            use windows_sys::Win32::Security::Authorization::SetNamedSecurityInfoW;
            use windows_sys::Win32::Security::PROTECTED_DACL_SECURITY_INFORMATION;
            let insecure = dir.path().join("insecure.key");
            fs::write(&insecure, &original).unwrap();
            let path: Vec<u16> = insecure.as_os_str().encode_wide().chain([0]).collect();
            // SAFETY: the path is terminated. A null DACL deliberately grants
            // everyone access to this test file without changing its contents.
            let status = unsafe {
                SetNamedSecurityInfoW(
                    path.as_ptr(),
                    SE_FILE_OBJECT,
                    DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION,
                    ptr::null_mut(),
                    ptr::null_mut(),
                    ptr::null_mut(),
                    ptr::null_mut(),
                )
            };
            assert_eq!(status, ERROR_SUCCESS);
            assert!(noise_identity_load_or_create(&insecure).is_err());
            assert_eq!(fs::read(&insecure).unwrap(), *original);
        }
        #[cfg(unix)]
        {
            fs::set_permissions(&key_file, fs::Permissions::from_mode(0o640)).unwrap();
            assert!(noise_identity_load_or_create(&key_file).is_err());
            fs::set_permissions(&key_file, fs::Permissions::from_mode(0o600)).unwrap();
            let alias = dir.path().join("linked.key");
            std::os::unix::fs::symlink(&key_file, &alias).unwrap();
            assert!(noise_identity_load_or_create(&alias).is_err());
            let missing = dir.path().join("missing.key");
            let dangling = dir.path().join("dangling.key");
            std::os::unix::fs::symlink(&missing, &dangling).unwrap();
            assert!(noise_identity_load_or_create(&dangling).is_err());
            assert!(!missing.exists());
            let fifo = dir.path().join("fifo.key");
            let name = CString::new(fifo.as_os_str().as_encoded_bytes()).unwrap();
            // SAFETY: the terminated name is owned and the mode is valid.
            assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
            assert!(noise_identity_load_or_create(&fifo).is_err());
        }

        // A truncated / wrong-size file is rejected, never silently re-minted.
        fs::write(&key_file, [0xAB; KEYPAIR_FILE_LEN - 1]).unwrap();
        let err =
            noise_identity_load_or_create(&key_file).expect_err("wrong-size keyfile rejected");
        assert!(err.contains("unexpected size"), "diagnostic: {err}");
    }

    #[cfg(windows)]
    #[test]
    fn noise_key_save_refuses_existing_windows_identity_without_changing_it() {
        let mut public = [0u8; KEY_LEN];
        let mut private = [0u8; KEY_LEN];

        // SAFETY: output buffers are valid and writable.
        let rc = unsafe { hew_noise_keygen(public.as_mut_ptr(), private.as_mut_ptr()) };
        assert_eq!(rc, 0);

        let dir = tempdir().unwrap();
        let path_buf = dir.path().join("noise.key");
        fs::write(&path_buf, [0xAA; KEYPAIR_FILE_LEN]).unwrap();
        let path = CString::new(path_buf.to_string_lossy().into_owned()).unwrap();

        // SAFETY: path and key pointers are valid.
        let save_rc =
            unsafe { hew_noise_key_save(path.as_ptr(), public.as_ptr(), private.as_ptr()) };
        assert_eq!(save_rc, -1);
        assert_eq!(fs::read(&path_buf).unwrap(), [0xAA; KEYPAIR_FILE_LEN]);
    }

    #[test]
    fn keypair_generate_returns_both_keys() {
        // SAFETY: no preconditions.
        let buf = unsafe { hew_noise_keypair_generate() };
        assert!(!buf.is_null());

        // SAFETY: buf is valid for KEYPAIR_FILE_LEN bytes (public || private).
        let public = unsafe { std::slice::from_raw_parts(buf, KEY_LEN) };
        // SAFETY: buf + KEY_LEN is within the KEYPAIR_FILE_LEN allocation.
        let private = unsafe { std::slice::from_raw_parts(buf.add(KEY_LEN), KEY_LEN) };
        assert!(
            !public.iter().all(|&b| b == 0),
            "public key must not be all zeros"
        );
        assert!(
            !private.iter().all(|&b| b == 0),
            "private key must not be all zeros"
        );
        assert_ne!(public, private, "public and private keys must differ");

        // SAFETY: buf was allocated by the sized-block allocator.
        unsafe { crate::mem::buf_free(buf.cast::<c_void>()) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }

    #[test]
    fn keypair_generate_private_key_derives_matching_public() {
        // SAFETY: no preconditions.
        let buf = unsafe { hew_noise_keypair_generate() };
        assert!(!buf.is_null());

        // SAFETY: buf is valid for KEYPAIR_FILE_LEN bytes.
        let returned_public = unsafe { std::slice::from_raw_parts(buf, KEY_LEN) }.to_vec();
        // SAFETY: buf + KEY_LEN is within the KEYPAIR_FILE_LEN allocation.
        let private = unsafe { std::slice::from_raw_parts(buf.add(KEY_LEN), KEY_LEN) };

        // Perform a Noise XX handshake using the generated private key as the
        // initiator's static key. After the exchange the responder sees the
        // initiator's public key via get_remote_static(). If it matches the
        // public key we got from hew_noise_keypair_generate, the pair is valid.
        let params: snow::params::NoiseParams = NOISE_PATTERN.parse().unwrap();

        let mut initiator = snow::Builder::new(params.clone())
            .local_private_key(private)
            .unwrap()
            .build_initiator()
            .unwrap();

        let responder_kp = snow::Builder::new(params.clone())
            .generate_keypair()
            .unwrap();
        let mut responder = snow::Builder::new(params)
            .local_private_key(&responder_kp.private)
            .unwrap()
            .build_responder()
            .unwrap();

        // XX three-message handshake: → e, ← e ee s es, → s se
        let mut msg = vec![0u8; 65535];
        let mut payload = vec![0u8; 65535];

        let len = initiator.write_message(&[], &mut msg).unwrap();
        responder.read_message(&msg[..len], &mut payload).unwrap();

        let len = responder.write_message(&[], &mut msg).unwrap();
        initiator.read_message(&msg[..len], &mut payload).unwrap();

        let len = initiator.write_message(&[], &mut msg).unwrap();
        responder.read_message(&msg[..len], &mut payload).unwrap();

        assert!(responder.is_handshake_finished());
        assert_eq!(
            responder.get_remote_static().unwrap(),
            &returned_public,
            "responder must see the public key returned by hew_noise_keypair_generate"
        );

        // SAFETY: buf was allocated by the sized-block allocator.
        unsafe { crate::mem::buf_free(buf.cast::<c_void>()) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }

    #[test]
    fn keypair_generate_produces_unique_pairs() {
        // SAFETY: no preconditions.
        let buf1 = unsafe { hew_noise_keypair_generate() };
        // SAFETY: no preconditions.
        let buf2 = unsafe { hew_noise_keypair_generate() };
        assert!(!buf1.is_null());
        assert!(!buf2.is_null());

        // SAFETY: buf1 is valid for KEYPAIR_FILE_LEN bytes.
        let pub1 = unsafe { std::slice::from_raw_parts(buf1, KEY_LEN) };
        // SAFETY: buf2 is valid for KEYPAIR_FILE_LEN bytes.
        let pub2 = unsafe { std::slice::from_raw_parts(buf2, KEY_LEN) };
        assert_ne!(pub1, pub2, "two generated public keys should differ");

        // SAFETY: buf1 + KEY_LEN is within the KEYPAIR_FILE_LEN allocation.
        let priv1 = unsafe { std::slice::from_raw_parts(buf1.add(KEY_LEN), KEY_LEN) };
        // SAFETY: buf2 + KEY_LEN is within the KEYPAIR_FILE_LEN allocation.
        let priv2 = unsafe { std::slice::from_raw_parts(buf2.add(KEY_LEN), KEY_LEN) };
        assert_ne!(priv1, priv2, "two generated private keys should differ");

        // SAFETY: buffers were allocated by the sized-block allocator.
        unsafe {
            crate::mem::buf_free(buf1.cast::<c_void>()); // ALLOCATOR-PAIRING: GlobalAlloc
            crate::mem::buf_free(buf2.cast::<c_void>()); // ALLOCATOR-PAIRING: GlobalAlloc
        }
    }
}
