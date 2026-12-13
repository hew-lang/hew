//! Hew runtime: JWT (JSON Web Token) creation and validation.
//!
//! Provides HMAC-based JWT encoding, decoding, and validation for compiled Hew
//! programs. The raw `hew_jwt_encode`/`hew_jwt_decode` entrypoints return
//! strings from `str_to_malloc` (the header-aware C-string allocator),
//! NUL-terminated; free them with [`hew_jwt_free`]. The Hew-facing `*_hew`
//! entrypoints return managed strings, released with `hew_string_drop`.
use hew_cabi::cabi::{cstr_to_str, str_to_malloc};
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use jsonwebtoken::{errors::ErrorKind, Algorithm, DecodingKey, EncodingKey, Header, Validation};
use std::os::raw::c_char;

#[cfg(target_os = "wasi")]
mod wasi;

/// Map an algorithm integer to a [`jsonwebtoken::Algorithm`].
///
/// 0 = HS256, 1 = HS384, 2 = HS512. Returns `None` for unknown values.
fn algo_from_i32(algo: i32) -> Option<Algorithm> {
    match algo {
        0 => Some(Algorithm::HS256),
        1 => Some(Algorithm::HS384),
        2 => Some(Algorithm::HS512),
        _ => None,
    }
}

/// Tagged error code surfaced across the JWT C ABI.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum HewJwtError {
    None = 0,
    AlgorithmUnsupported = 1,
    InvalidKey = 2,
    TokenMalformed = 3,
    SignatureInvalid = 4,
    ClaimsExpired = 5,
    AllocationFailure = 6,
    ClaimsInvalid = 7,
}

#[cfg(test)]
use std::cell::Cell;
#[cfg(test)]
std::thread_local! {
    static FAIL_NEXT_JWT_ALLOCATIONS: Cell<Option<usize>> = const { Cell::new(None) };
}

/// Store `err` in the per-actor slot by encoding its discriminant as a string.
///
/// `HewJwtError` has only unit variants 0..=7 with no payload, so the integer
/// discriminant round-trips losslessly. When `err` is `None` the slot is cleared
/// (matching the "no entry == None" invariant).
fn set_last_jwt_error(err: HewJwtError) {
    if err == HewJwtError::None {
        hew_runtime::parse_error_slot::clear_error(
            hew_runtime::parse_error_slot::ErrorSlotKind::Jwt,
        );
    } else {
        hew_runtime::parse_error_slot::set_error(
            hew_runtime::parse_error_slot::ErrorSlotKind::Jwt,
            (err as i32).to_string(),
        );
    }
}

/// Retrieve the last JWT error from the per-actor slot.
///
/// Returns `HewJwtError::None` when no error is stored (slot absent).
/// If the slot contains an unparseable discriminant, returns the fail-closed
/// sentinel `HewJwtError::TokenMalformed` to ensure a poisoned slot never
/// silently maps to success.
fn last_jwt_error() -> HewJwtError {
    let Some(s) =
        hew_runtime::parse_error_slot::get_error(hew_runtime::parse_error_slot::ErrorSlotKind::Jwt)
    else {
        return HewJwtError::None;
    };
    // The explicit `3 => TokenMalformed` arm documents the real discriminant
    // for that error; the `_` arm is the distinct fail-closed catch-all for a
    // poisoned slot. They intentionally share a body — keep both for clarity.
    #[allow(
        clippy::match_same_arms,
        reason = "explicit code-3 mapping and the fail-closed catch-all are intentionally distinct"
    )]
    match s.parse::<i32>().unwrap_or(-1) {
        1 => HewJwtError::AlgorithmUnsupported,
        2 => HewJwtError::InvalidKey,
        3 => HewJwtError::TokenMalformed,
        4 => HewJwtError::SignatureInvalid,
        5 => HewJwtError::ClaimsExpired,
        6 => HewJwtError::AllocationFailure,
        7 => HewJwtError::ClaimsInvalid,
        // Fail closed: a present slot only ever holds discriminants 1..=7 (the
        // `None` case clears the slot, so it returns early above). Any other
        // value here is a poisoned slot — an unparseable string, an out-of-range
        // code, or a stored `0`. Mapping it to `None` would read a swallowed
        // crypto error as success; surface `TokenMalformed` instead so a
        // poisoned slot never silently decodes to Ok.
        _ => HewJwtError::TokenMalformed,
    }
}

#[cfg(test)]
fn fail_jwt_allocations_after(successes_before_failure: usize) {
    FAIL_NEXT_JWT_ALLOCATIONS.with(|remaining| remaining.set(Some(successes_before_failure)));
}

#[cfg(test)]
fn reset_jwt_allocation_failures() {
    FAIL_NEXT_JWT_ALLOCATIONS.with(|remaining| remaining.set(None));
}

#[cfg(test)]
fn should_fail_jwt_allocation() -> bool {
    FAIL_NEXT_JWT_ALLOCATIONS.with(|remaining| match remaining.get() {
        Some(0) => true,
        Some(count) => {
            remaining.set(Some(count - 1));
            false
        }
        None => false,
    })
}

#[cfg(not(test))]
fn should_fail_jwt_allocation() -> bool {
    false
}

fn jwt_str_to_malloc(s: &str) -> *mut c_char {
    if should_fail_jwt_allocation() {
        return std::ptr::null_mut();
    }
    str_to_malloc(s)
}

unsafe fn write_err_out(err_out: *mut HewJwtError, err: HewJwtError) {
    if !err_out.is_null() {
        // SAFETY: caller provided a valid out-pointer when non-null.
        unsafe { *err_out = err };
    }
}

unsafe fn input_str<'a>(ptr: *const c_char, err: HewJwtError) -> Result<&'a str, HewJwtError> {
    // SAFETY: caller guarantees `ptr` is either null or a valid NUL-terminated C string.
    unsafe { cstr_to_str(ptr) }.ok_or(err)
}

fn classify_jwt_error(kind: &ErrorKind) -> HewJwtError {
    match kind {
        ErrorKind::InvalidEcdsaKey
        | ErrorKind::InvalidEddsaKey
        | ErrorKind::InvalidRsaKey(_)
        | ErrorKind::RsaFailedSigning
        | ErrorKind::Signing(_)
        | ErrorKind::InvalidKeyFormat
        | ErrorKind::Provider(_) => HewJwtError::InvalidKey,
        ErrorKind::InvalidAlgorithmName | ErrorKind::MissingAlgorithm => {
            HewJwtError::AlgorithmUnsupported
        }
        ErrorKind::InvalidSignature | ErrorKind::InvalidAlgorithm => HewJwtError::SignatureInvalid,
        ErrorKind::ExpiredSignature => HewJwtError::ClaimsExpired,
        ErrorKind::MissingRequiredClaim(_)
        | ErrorKind::InvalidClaimFormat(_)
        | ErrorKind::InvalidIssuer
        | ErrorKind::InvalidAudience
        | ErrorKind::InvalidSubject
        | ErrorKind::ImmatureSignature => HewJwtError::ClaimsInvalid,
        _ => HewJwtError::TokenMalformed,
    }
}

fn validate_hmac_secret(secret: &str, algorithm: Algorithm) -> Result<(), HewJwtError> {
    let minimum = match algorithm {
        Algorithm::HS256 => 32,
        Algorithm::HS384 => 48,
        Algorithm::HS512 => 64,
        _ => return Err(HewJwtError::AlgorithmUnsupported),
    };
    if secret.len() < minimum {
        return Err(HewJwtError::InvalidKey);
    }
    #[cfg(target_os = "wasi")]
    wasi::install()?;
    Ok(())
}

fn validation_for(
    algorithm: Algorithm,
    expected_issuer: Option<&str>,
    expected_audience: Option<&str>,
) -> Result<Validation, HewJwtError> {
    let mut validation = Validation::new(algorithm);
    validation.leeway = 0;
    validation.validate_nbf = true;
    match (expected_issuer, expected_audience) {
        (None, None) => {}
        (Some(issuer), Some(audience)) if !issuer.is_empty() && !audience.is_empty() => {
            validation.set_required_spec_claims(&["exp", "iss", "aud"]);
            validation.set_issuer(&[issuer]);
            validation.set_audience(&[audience]);
        }
        _ => return Err(HewJwtError::ClaimsInvalid),
    }
    Ok(validation)
}

/// Shared encode logic once `payload_json` and `secret` are resolved to `&str`.
fn encode_core(payload_str: &str, secret_str: &str, algo: i32) -> Result<String, HewJwtError> {
    let algorithm = algo_from_i32(algo).ok_or(HewJwtError::AlgorithmUnsupported)?;
    validate_hmac_secret(secret_str, algorithm)?;
    let claims: serde_json::Value =
        serde_json::from_str(payload_str).map_err(|_| HewJwtError::TokenMalformed)?;

    jsonwebtoken::encode(
        &Header::new(algorithm),
        &claims,
        &EncodingKey::from_secret(secret_str.as_bytes()),
    )
    .map_err(|err| classify_jwt_error(err.kind()))
}

/// Shared decode logic once `token` and `secret` are resolved to `&str`.
fn decode_core(token_str: &str, secret_str: &str, algo: i32) -> Result<String, HewJwtError> {
    decode_with_policy_core(token_str, secret_str, algo, None, None)
}

fn decode_with_policy_core(
    token_str: &str,
    secret_str: &str,
    algo: i32,
    expected_issuer: Option<&str>,
    expected_audience: Option<&str>,
) -> Result<String, HewJwtError> {
    let claims = verify_core(
        token_str,
        secret_str,
        algo,
        expected_issuer,
        expected_audience,
    )?;
    serde_json::to_string(&claims).map_err(|_| HewJwtError::TokenMalformed)
}

fn verify_core(
    token_str: &str,
    secret_str: &str,
    algo: i32,
    expected_issuer: Option<&str>,
    expected_audience: Option<&str>,
) -> Result<serde_json::Value, HewJwtError> {
    let algorithm = algo_from_i32(algo).ok_or(HewJwtError::AlgorithmUnsupported)?;
    validate_hmac_secret(secret_str, algorithm)?;
    let key = DecodingKey::from_secret(secret_str.as_bytes());
    let validation = validation_for(algorithm, expected_issuer, expected_audience)?;
    let data = jsonwebtoken::decode::<serde_json::Value>(token_str, &key, &validation)
        .map_err(|err| classify_jwt_error(err.kind()))?;
    let claims = data.claims;
    if claims.get("sub").is_some_and(|value| !value.is_string())
        || claims.get("iss").is_some_and(|value| !value.is_string())
        || claims.get("aud").is_some_and(|value| {
            !value.is_string()
                && !value
                    .as_array()
                    .is_some_and(|values| values.iter().all(serde_json::Value::is_string))
        })
    {
        return Err(HewJwtError::ClaimsInvalid);
    }
    match (expected_issuer, expected_audience) {
        (None, None) if claims.get("aud").is_some() => Err(HewJwtError::ClaimsInvalid),
        (Some(issuer), Some(_))
            if claims.get("iss").and_then(serde_json::Value::as_str) == Some(issuer) =>
        {
            Ok(claims)
        }
        (None, None) => Ok(claims),
        _ => Err(HewJwtError::ClaimsInvalid),
    }
}

unsafe fn encode_impl(
    payload_json: *const c_char,
    secret: *const c_char,
    algo: i32,
) -> Result<String, HewJwtError> {
    // SAFETY: `payload_json` is forwarded from the FFI caller under this function's contract.
    let payload_str = unsafe { input_str(payload_json, HewJwtError::TokenMalformed) }?;
    // SAFETY: `secret` is forwarded from the FFI caller under this function's contract.
    let secret_str = unsafe { input_str(secret, HewJwtError::InvalidKey) }?;
    encode_core(payload_str, secret_str, algo)
}

unsafe fn decode_impl(
    token: *const c_char,
    secret: *const c_char,
    algo: i32,
) -> Result<String, HewJwtError> {
    // SAFETY: `token` is forwarded from the FFI caller under this function's contract.
    let token_str = unsafe { input_str(token, HewJwtError::TokenMalformed) }?;
    // SAFETY: `secret` is forwarded from the FFI caller under this function's contract.
    let secret_str = unsafe { input_str(secret, HewJwtError::InvalidKey) }?;
    decode_core(token_str, secret_str, algo)
}

fn malloc_or_allocation_failure(s: &str) -> Result<*mut c_char, HewJwtError> {
    let ptr = jwt_str_to_malloc(s);
    if ptr.is_null() {
        Err(HewJwtError::AllocationFailure)
    } else {
        Ok(ptr)
    }
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Return the last JWT error observed through the Hew compatibility wrappers.
#[no_mangle]
pub extern "C" fn hew_jwt_last_error_code() -> i32 {
    last_jwt_error() as i32
}

/// Create a signed JWT from a JSON payload string.
///
/// `payload_json` is a JSON object string containing the claims. `algo`
/// selects the HMAC algorithm: 0 = HS256, 1 = HS384, 2 = HS512.
///
/// Returns a `malloc`-allocated, NUL-terminated JWT string, or null on error.
/// On failure, writes a discriminator to `err_out` when non-null. The caller
/// must free the returned string with [`hew_jwt_free`].
///
/// # Safety
///
/// `payload_json`, `secret`, and `err_out` (when non-null) must be valid.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_encode(
    payload_json: *const c_char,
    secret: *const c_char,
    algo: i32,
    err_out: *mut HewJwtError,
) -> *mut c_char {
    // SAFETY: `err_out` is an optional caller-provided out-pointer.
    unsafe { write_err_out(err_out, HewJwtError::None) };

    // SAFETY: arguments satisfy this function's FFI contract.
    match unsafe { encode_impl(payload_json, secret, algo) } {
        Ok(token) => match malloc_or_allocation_failure(&token) {
            Ok(ptr) => ptr,
            Err(err) => {
                // SAFETY: `err_out` is an optional caller-provided out-pointer.
                unsafe { write_err_out(err_out, err) };
                std::ptr::null_mut()
            }
        },
        Err(err) => {
            // SAFETY: `err_out` is an optional caller-provided out-pointer.
            unsafe { write_err_out(err_out, err) };
            std::ptr::null_mut()
        }
    }
}

/// Hew-facing compatibility wrapper for [`hew_jwt_encode`], returning a
/// managed string.
///
/// # Safety
///
/// `payload_json` and `secret` must be null (canonical empty) or live managed
/// string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_encode_hew(
    payload_json: *const HewString,
    secret: *const HewString,
    algo: i32,
) -> *mut HewString {
    // SAFETY: payload_json and secret are null (canonical empty) or live managed strings.
    let payload_str = unsafe { string_as_str(payload_json) };
    // SAFETY: payload_json and secret are null (canonical empty) or live managed strings.
    let secret_str = unsafe { string_as_str(secret) };
    match encode_core(payload_str, secret_str, algo) {
        Ok(token) => {
            set_last_jwt_error(HewJwtError::None);
            string_from_str(&token)
        }
        Err(err) => {
            set_last_jwt_error(err);
            std::ptr::null_mut()
        }
    }
}

/// Decode and validate a JWT, returning the payload as a JSON string.
///
/// Returns a `malloc`-allocated, NUL-terminated JSON string, or null if the
/// token is invalid or expired. On failure, writes a discriminator to `err_out`
/// when non-null. The caller must free the returned string with
/// [`hew_jwt_free`].
///
/// # Safety
///
/// `token`, `secret`, and `err_out` (when non-null) must be valid.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_decode(
    token: *const c_char,
    secret: *const c_char,
    algo: i32,
    err_out: *mut HewJwtError,
) -> *mut c_char {
    // SAFETY: `err_out` is an optional caller-provided out-pointer.
    unsafe { write_err_out(err_out, HewJwtError::None) };

    // SAFETY: arguments satisfy this function's FFI contract.
    match unsafe { decode_impl(token, secret, algo) } {
        Ok(json) => match malloc_or_allocation_failure(&json) {
            Ok(ptr) => ptr,
            Err(err) => {
                // SAFETY: `err_out` is an optional caller-provided out-pointer.
                unsafe { write_err_out(err_out, err) };
                std::ptr::null_mut()
            }
        },
        Err(err) => {
            // SAFETY: `err_out` is an optional caller-provided out-pointer.
            unsafe { write_err_out(err_out, err) };
            std::ptr::null_mut()
        }
    }
}

/// Hew-facing compatibility wrapper for [`hew_jwt_decode`], returning a
/// managed string.
///
/// # Safety
///
/// `token` and `secret` must be null (canonical empty) or live managed string
/// handles.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_decode_hew(
    token: *const HewString,
    secret: *const HewString,
    algo: i32,
) -> *mut HewString {
    // SAFETY: token and secret are null (canonical empty) or live managed strings.
    let token_str = unsafe { string_as_str(token) };
    // SAFETY: token and secret are null (canonical empty) or live managed strings.
    let secret_str = unsafe { string_as_str(secret) };
    match decode_core(token_str, secret_str, algo) {
        Ok(json) => {
            set_last_jwt_error(HewJwtError::None);
            string_from_str(&json)
        }
        Err(err) => {
            set_last_jwt_error(err);
            std::ptr::null_mut()
        }
    }
}

/// Decode a JWT while requiring an exact issuer and audience.
///
/// Signature, algorithm, expiration and optional not-before validation are
/// applied as for [`hew_jwt_decode_hew`]. The token must also contain matching
/// `iss` and `aud` claims.
///
/// # Safety
///
/// All arguments must be null (canonical empty) or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_decode_with_policy_hew(
    token: *const HewString,
    secret: *const HewString,
    algo: i32,
    expected_issuer: *const HewString,
    expected_audience: *const HewString,
) -> *mut HewString {
    // SAFETY: all inputs are null (canonical empty) or live managed strings.
    let (token_str, secret_str, issuer, audience) = unsafe {
        (
            string_as_str(token),
            string_as_str(secret),
            string_as_str(expected_issuer),
            string_as_str(expected_audience),
        )
    };
    match decode_with_policy_core(token_str, secret_str, algo, Some(issuer), Some(audience)) {
        Ok(json) => {
            set_last_jwt_error(HewJwtError::None);
            string_from_str(&json)
        }
        Err(err) => {
            set_last_jwt_error(err);
            std::ptr::null_mut()
        }
    }
}

/// Decode a JWT without signature verification (for inspection only).
///
/// **Warning:** This does NOT verify the token's signature or validate claims.
/// Do not trust the output for security decisions.
///
/// Returns an owned managed string holding the claims JSON, or null on error.
/// Release it with `hew_string_drop`.
///
/// # Safety
///
/// `token` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_decode_insecure(token: *const HewString) -> *mut HewString {
    // SAFETY: token is null (canonical empty) or a live managed string.
    let token_str = unsafe { string_as_str(token) };
    let decode_inner = || -> Option<String> {
        let data = jsonwebtoken::dangerous::insecure_decode::<serde_json::Value>(token_str).ok()?;
        serde_json::to_string(&data.claims).ok()
    };

    if let Some(json) = decode_inner() {
        let result = string_from_str(&json);
        set_last_jwt_error(if result.is_null() {
            HewJwtError::AllocationFailure
        } else {
            HewJwtError::None
        });
        result
    } else {
        set_last_jwt_error(HewJwtError::TokenMalformed);
        std::ptr::null_mut()
    }
}

/// Validate a JWT without returning the payload.
///
/// Returns:
/// -  `1` — valid
/// -  `0` — invalid (bad signature, malformed, etc.)
/// - `-1` — expired
/// - `-2` — error (unknown algorithm)
///
/// # Safety
///
/// `token` and `secret` must be null (canonical empty) or live managed string
/// handles.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_validate(
    token: *const HewString,
    secret: *const HewString,
    algo: i32,
) -> i32 {
    // SAFETY: token and secret are null (canonical empty) or live managed strings.
    let token_str = unsafe { string_as_str(token) };
    // SAFETY: token and secret are null (canonical empty) or live managed strings.
    let secret_str = unsafe { string_as_str(secret) };
    match verify_core(token_str, secret_str, algo, None, None) {
        Ok(_) => 1,
        Err(HewJwtError::ClaimsExpired) => -1,
        Err(HewJwtError::AlgorithmUnsupported) => -2,
        Err(_) => 0,
    }
}

/// Validate a JWT while requiring an exact issuer and audience.
///
/// # Safety
///
/// All arguments must be null (canonical empty) or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_validate_with_policy(
    token: *const HewString,
    secret: *const HewString,
    algo: i32,
    expected_issuer: *const HewString,
    expected_audience: *const HewString,
) -> i32 {
    // SAFETY: all inputs are null (canonical empty) or live managed strings.
    let (token_str, secret_str, issuer, audience) = unsafe {
        (
            string_as_str(token),
            string_as_str(secret),
            string_as_str(expected_issuer),
            string_as_str(expected_audience),
        )
    };
    match verify_core(token_str, secret_str, algo, Some(issuer), Some(audience)) {
        Ok(_) => 1,
        Err(HewJwtError::ClaimsExpired) => -1,
        Err(HewJwtError::AlgorithmUnsupported) => -2,
        Err(_) => 0,
    }
}

/// Free a C string previously returned by [`hew_jwt_encode`],
/// [`hew_jwt_decode`], or [`hew_jwt_decode_insecure`].
///
/// # Safety
///
/// `s` must be a pointer previously returned by a `hew_jwt_*` function,
/// and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_jwt_free(s: *mut c_char) {
    if s.is_null() {
        return;
    }
    // SAFETY: s came from the header-aware C-string allocator and has not been freed.
    unsafe { hew_cabi::cabi::free_cstring(s) }; // CSTRING-FREE: str-open (frees str_to_malloc output)
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;
    use std::ffi::{CStr, CString};

    struct AllocationFailureGuard;

    impl AllocationFailureGuard {
        fn after(successes_before_failure: usize) -> Self {
            fail_jwt_allocations_after(successes_before_failure);
            Self
        }
    }

    impl Drop for AllocationFailureGuard {
        fn drop(&mut self) {
            reset_jwt_allocation_failures();
        }
    }

    /// Helper: read a C string pointer and free it.
    unsafe fn read_and_free(ptr: *mut c_char) -> String {
        assert!(!ptr.is_null(), "expected non-null C string");
        // SAFETY: ptr is a valid NUL-terminated C string from malloc.
        let s = unsafe { CStr::from_ptr(ptr) }.to_str().unwrap().to_owned();
        // SAFETY: ptr was allocated with malloc.
        unsafe { hew_jwt_free(ptr) };
        s
    }

    unsafe fn encode_err(
        payload: *const c_char,
        secret: *const c_char,
        algo: i32,
    ) -> (*mut c_char, HewJwtError) {
        let mut err = HewJwtError::AllocationFailure;
        // SAFETY: test helpers pass valid arguments for the selected scenario.
        let ptr = unsafe { hew_jwt_encode(payload, secret, algo, &raw mut err) };
        (ptr, err)
    }

    unsafe fn decode_err(
        token: *const c_char,
        secret: *const c_char,
        algo: i32,
    ) -> (*mut c_char, HewJwtError) {
        let mut err = HewJwtError::AllocationFailure;
        // SAFETY: test helpers pass valid arguments for the selected scenario.
        let ptr = unsafe { hew_jwt_decode(token, secret, algo, &raw mut err) };
        (ptr, err)
    }

    fn valid_payload() -> CString {
        CString::new(r#"{"sub":"user1","role":"admin","exp":4102444800}"#).unwrap()
    }

    fn valid_secret() -> CString {
        CString::new("this secret is only for Hew tests and must never be used in production")
            .unwrap()
    }

    fn mint_token(payload: &CString, secret: &CString, algo: i32) -> String {
        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (token_ptr, err) = encode_err(payload.as_ptr(), secret.as_ptr(), algo);
            assert_eq!(err, HewJwtError::None);
            read_and_free(token_ptr)
        }
    }

    #[test]
    fn encode_success_sets_none() {
        let payload = valid_payload();
        let secret = valid_secret();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (token_ptr, err) = encode_err(payload.as_ptr(), secret.as_ptr(), 0);
            assert_eq!(err, HewJwtError::None);
            let token = read_and_free(token_ptr);
            assert!(token.contains('.'));
        }
    }

    #[test]
    fn encode_reports_algorithm_unsupported() {
        let payload = valid_payload();
        let secret = valid_secret();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (token_ptr, err) = encode_err(payload.as_ptr(), secret.as_ptr(), 99);
            assert!(token_ptr.is_null());
            assert_eq!(err, HewJwtError::AlgorithmUnsupported);
        }
    }

    #[test]
    fn encode_reports_invalid_key_for_bad_secret_utf8() {
        let payload = valid_payload();
        let bad_secret = CString::new(vec![0xff]).unwrap();

        // SAFETY: pointers are valid NUL-terminated byte sequences.
        unsafe {
            let (token_ptr, err) = encode_err(payload.as_ptr(), bad_secret.as_ptr(), 0);
            assert!(token_ptr.is_null());
            assert_eq!(err, HewJwtError::InvalidKey);
        }
    }

    #[test]
    fn encode_reports_token_malformed_for_bad_payload() {
        let secret = valid_secret();
        let bad_payload = CString::new("not valid json").unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (token_ptr, err) = encode_err(bad_payload.as_ptr(), secret.as_ptr(), 0);
            assert!(token_ptr.is_null());
            assert_eq!(err, HewJwtError::TokenMalformed);
        }
    }

    #[test]
    fn encode_reports_allocation_failure() {
        let payload = valid_payload();
        let secret = valid_secret();
        let _guard = AllocationFailureGuard::after(0);

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (token_ptr, err) = encode_err(payload.as_ptr(), secret.as_ptr(), 0);
            assert!(token_ptr.is_null());
            assert_eq!(err, HewJwtError::AllocationFailure);
        }
    }

    #[test]
    fn decode_success_sets_none() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 0);
            assert_eq!(err, HewJwtError::None);
            let decoded = read_and_free(decoded_ptr);
            let claims: serde_json::Value = serde_json::from_str(&decoded).unwrap();
            assert_eq!(claims["sub"], "user1");
            assert_eq!(claims["role"], "admin");
        }
    }

    #[test]
    fn decode_reports_algorithm_unsupported() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 99);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::AlgorithmUnsupported);
        }
    }

    #[test]
    fn decode_reports_invalid_key_for_null_secret() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();

        // SAFETY: null secret is explicitly classified.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), std::ptr::null(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::InvalidKey);
        }
    }

    #[test]
    fn decode_reports_token_malformed_for_bad_token_utf8() {
        let secret = valid_secret();
        let bad_token = CString::new(vec![0xff]).unwrap();

        // SAFETY: pointers are valid NUL-terminated byte sequences.
        unsafe {
            let (decoded_ptr, err) = decode_err(bad_token.as_ptr(), secret.as_ptr(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::TokenMalformed);
        }
    }

    #[test]
    fn decode_reports_signature_invalid_for_wrong_secret() {
        let payload = valid_payload();
        let secret = valid_secret();
        let wrong_secret =
            CString::new("this different secret is only for tests and must never be used live")
                .unwrap();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), wrong_secret.as_ptr(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::SignatureInvalid);
        }
    }

    #[test]
    fn decode_reports_claims_expired() {
        let payload = CString::new(r#"{"sub":"user1","exp":1}"#).unwrap();
        let secret =
            CString::new("this secret is only for Hew tests and must never be used in production")
                .unwrap();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::ClaimsExpired);
        }
    }

    #[test]
    fn decode_reports_allocation_failure() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 0);
        let token_c = CString::new(token).unwrap();
        let _guard = AllocationFailureGuard::after(0);

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(err, HewJwtError::AllocationFailure);
        }
    }

    /// Crypto parity gate: HS384 round-trips (encode with algo=1, decode with
    /// algo=1) just like the existing HS256 (algo=0) coverage above. Every
    /// prior round-trip test in this module used `"HS256"`/`algo=0`
    /// literally; HS384/HS512 had zero coverage before this test.
    #[test]
    fn hs384_round_trips_encode_and_decode() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 1);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 1);
            assert_eq!(err, HewJwtError::None);
            let decoded = read_and_free(decoded_ptr);
            let claims: serde_json::Value = serde_json::from_str(&decoded).unwrap();
            assert_eq!(claims["sub"], "user1");
            assert_eq!(claims["role"], "admin");
        }
    }

    /// Crypto parity gate: HS512 round-trips (encode with algo=2, decode with
    /// algo=2). See `hs384_round_trips_encode_and_decode`.
    #[test]
    fn hs512_round_trips_encode_and_decode() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 2);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 2);
            assert_eq!(err, HewJwtError::None);
            let decoded = read_and_free(decoded_ptr);
            let claims: serde_json::Value = serde_json::from_str(&decoded).unwrap();
            assert_eq!(claims["sub"], "user1");
            assert_eq!(claims["role"], "admin");
        }
    }

    /// Crypto parity gate: a token signed with one algorithm must be
    /// rejected (not crash, not silently accepted) when decoded against a
    /// different algorithm. `jsonwebtoken::Validation::new(algorithm)`
    /// checks the token header's `alg` claim against the decode-side
    /// algorithm; a mismatch classifies as `SignatureInvalid` via
    /// `classify_jwt_error`'s `InvalidAlgorithm` arm.
    #[test]
    fn decode_rejects_token_signed_with_different_algorithm() {
        let payload = valid_payload();
        let secret = valid_secret();
        // Sign with HS384 (algo=1), attempt to decode as HS256 (algo=0).
        let token = mint_token(&payload, &secret, 1);
        let token_c = CString::new(token).unwrap();

        // SAFETY: CStrings are valid NUL-terminated C strings.
        unsafe {
            let (decoded_ptr, err) = decode_err(token_c.as_ptr(), secret.as_ptr(), 0);
            assert!(
                decoded_ptr.is_null(),
                "cross-algorithm decode must not silently succeed"
            );
            assert_eq!(err, HewJwtError::SignatureInvalid);
        }
    }

    #[test]
    fn hew_wrappers_track_last_error_code() {
        let payload = ManagedString::new(r#"{"sub":"user1","role":"admin","exp":4102444800}"#);
        let secret = ManagedString::new(
            "this secret is only for Hew tests and must never be used in production",
        );
        let wrong_secret = ManagedString::new(
            "this different secret is only for tests and must never be used live",
        );

        // SAFETY: all managed strings are live for the duration of the calls below.
        unsafe {
            let token_ptr = hew_jwt_encode_hew(payload.as_ptr(), secret.as_ptr(), 0);
            assert_eq!(hew_jwt_last_error_code(), HewJwtError::None as i32);
            assert!(!token_ptr.is_null());
            let token = ManagedString::new(string_as_str(token_ptr));
            string_release(token_ptr);

            // Decoding with the wrong secret tracks SignatureInvalid on the slot.
            let decoded_ptr = hew_jwt_decode_hew(token.as_ptr(), wrong_secret.as_ptr(), 0);
            assert!(decoded_ptr.is_null());
            assert_eq!(
                hew_jwt_last_error_code(),
                HewJwtError::SignatureInvalid as i32
            );

            // A null secret is the canonical empty string under the managed
            // string ABI, not a distinguishable "missing" marker: it never
            // verifies against a token signed with a real secret, whatever
            // JWT error the mismatch classifies as.
            let null_decoded_ptr = hew_jwt_decode_hew(token.as_ptr(), std::ptr::null(), 0);
            assert!(null_decoded_ptr.is_null());
            assert_ne!(hew_jwt_last_error_code(), HewJwtError::None as i32);
        }
    }

    #[test]
    fn insecure_decode_skips_verification() {
        let payload = CString::new(r#"{"sub":"user1","data":"hello"}"#).unwrap();
        let secret =
            CString::new("this secret is only for Hew tests and must never be used in production")
                .unwrap();
        let token = mint_token(&payload, &secret, 0);
        let token_m = ManagedString::new(&token);

        // SAFETY: token_m is a live managed string handle.
        unsafe {
            let decoded_ptr = hew_jwt_decode_insecure(token_m.as_ptr());
            assert!(!decoded_ptr.is_null());
            let decoded = string_as_str(decoded_ptr).to_owned();
            string_release(decoded_ptr);
            let claims: serde_json::Value = serde_json::from_str(&decoded).unwrap();
            assert_eq!(claims["sub"], "user1");
            assert_eq!(claims["data"], "hello");
        }
    }

    #[test]
    fn validate_distinguishes_valid_invalid_and_expired() {
        let payload = valid_payload();
        let secret = valid_secret();
        let token = mint_token(&payload, &secret, 0);
        let token_m = ManagedString::new(&token);
        let secret_m = ManagedString::new(
            "this secret is only for Hew tests and must never be used in production",
        );
        let wrong_secret_m = ManagedString::new(
            "this different secret is only for tests and must never be used live",
        );

        let expired_payload = CString::new(r#"{"sub":"user1","exp":1}"#).unwrap();
        let expired_secret =
            CString::new("this secret is only for Hew tests and must never be used in production")
                .unwrap();
        let expired_token = mint_token(&expired_payload, &expired_secret, 0);
        let expired_token_m = ManagedString::new(&expired_token);
        let expired_secret_m = ManagedString::new(
            "this secret is only for Hew tests and must never be used in production",
        );

        // SAFETY: all managed strings are live for the duration of the calls below.
        unsafe {
            assert_eq!(hew_jwt_validate(token_m.as_ptr(), secret_m.as_ptr(), 0), 1);
            assert_eq!(
                hew_jwt_validate(token_m.as_ptr(), wrong_secret_m.as_ptr(), 0),
                0
            );
            assert_eq!(
                hew_jwt_validate(expired_token_m.as_ptr(), expired_secret_m.as_ptr(), 0),
                -1
            );
        }
    }

    #[test]
    fn free_null_is_noop() {
        // SAFETY: null is explicitly handled.
        unsafe { hew_jwt_free(std::ptr::null_mut()) };
    }

    #[test]
    fn jwt_error_slot_round_trips_known_variants() {
        // Verify that each HewJwtError variant encodes and decodes losslessly.
        // This guards against silent truncation or loss of discriminant bits.
        let variants = [
            HewJwtError::None,
            HewJwtError::AlgorithmUnsupported,
            HewJwtError::InvalidKey,
            HewJwtError::TokenMalformed,
            HewJwtError::SignatureInvalid,
            HewJwtError::ClaimsExpired,
            HewJwtError::AllocationFailure,
            HewJwtError::ClaimsInvalid,
        ];

        for variant in variants {
            set_last_jwt_error(variant);
            let recovered = last_jwt_error();
            assert_eq!(
                recovered, variant,
                "error variant {variant:?} did not round-trip through error slot"
            );
        }
    }

    /// Teeth-test for finding JWT-3: a poisoned error slot must fail closed.
    ///
    /// `last_jwt_error` maps any present-but-unrecognized slot value to
    /// `TokenMalformed`, NOT `None`. Mapping it to `None` would read a swallowed
    /// crypto error as success (a fail-open in the dangerous direction). Each
    /// poisoned form below — an out-of-range code, a stored `0`, a negative
    /// value, and an unparseable string — must decode to `TokenMalformed`.
    #[test]
    fn poisoned_error_slot_fails_closed_to_token_malformed() {
        use hew_runtime::parse_error_slot::{clear_error, set_error, ErrorSlotKind};

        for poison in ["99", "0", "-1", "garbage", "8"] {
            set_error(ErrorSlotKind::Jwt, poison.to_string());
            let recovered = last_jwt_error();
            assert_eq!(
                recovered,
                HewJwtError::TokenMalformed,
                "poisoned slot {poison:?} must fail closed to TokenMalformed, not decode as success"
            );
            assert_ne!(
                recovered,
                HewJwtError::None,
                "poisoned slot {poison:?} must NOT read as None (= Ok)"
            );
        }
        clear_error(ErrorSlotKind::Jwt);

        // A genuinely absent slot still means None (no error occurred).
        assert_eq!(
            last_jwt_error(),
            HewJwtError::None,
            "a cleared/absent slot must decode to None"
        );
    }

    /// FFI signature-parity guard (`uuid.rs`-style scalar pin).
    ///
    /// `hew_jwt_last_error_code` returns `i32` on the Rust side (`#[no_mangle]`
    /// above). The Hew binding in `jwt.hew` must declare the same return
    /// type, or the compiled call reads the error code through a mismatched
    /// ABI width. This test parses the `.hew` extern block and fails closed
    /// if the declared return type is anything other than `-> i32`.
    #[test]
    fn hew_binding_declares_jwt_last_error_code_returns_i32() {
        let _: extern "C" fn() -> i32 = hew_jwt_last_error_code;
        let hew_src = include_str!("../../std/crypto/jwt/jwt.hew");

        let decl = hew_src
            .lines()
            .map(str::trim)
            .find(|line| line.starts_with("fn hew_jwt_last_error_code"))
            .expect("jwt.hew must declare an extern `fn hew_jwt_last_error_code`");

        let signature = decl.split("//").next().unwrap_or(decl).trim();

        assert!(
            signature.contains("-> i32"),
            "jwt.hew binding for hew_jwt_last_error_code must return i32 to \
             match the Rust `#[no_mangle] -> i32` signature; found: {signature:?}"
        );
    }

    /// FFI signature-parity guard (`uuid.rs`-style scalar pin).
    ///
    /// `hew_jwt_validate` returns `i32` on the Rust side (`#[no_mangle]`
    /// above). The Hew binding in `jwt.hew` must declare the same return
    /// type, or the compiled call reads the validation result through a
    /// mismatched ABI width. This test parses the `.hew` extern block and
    /// fails closed if the declared return type is anything other than
    /// `-> i32`.
    #[test]
    fn hew_binding_declares_jwt_validate_returns_i32() {
        let _: unsafe extern "C" fn(*const HewString, *const HewString, i32) -> i32 =
            hew_jwt_validate;
        let hew_src = include_str!("../../std/crypto/jwt/jwt.hew");

        let decl = hew_src
            .lines()
            .map(str::trim)
            .find(|line| line.starts_with("fn hew_jwt_validate"))
            .expect("jwt.hew must declare an extern `fn hew_jwt_validate`");

        let signature = decl.split("//").next().unwrap_or(decl).trim();

        assert!(
            signature.contains("-> i32"),
            "jwt.hew binding for hew_jwt_validate must return i32 to match \
             the Rust `#[no_mangle] -> i32` signature; found: {signature:?}"
        );
    }
}
