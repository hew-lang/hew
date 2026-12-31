//! Hew runtime: JWT (JSON Web Token) creation and validation.
//!
//! Provides HMAC-based JWT encoding, decoding, and validation for compiled Hew
//! programs. The entry points return managed strings, released with
//! `hew_string_drop`.
use hew_auth::jwt;
pub use hew_auth::jwt::HewJwtError;
use hew_cabi::string::{string_as_str, string_from_str, HewString};

/// Store `err` and its diagnostic detail in the per-actor slot as `"<code>:<detail>"`.
///
/// When `err` is `None` the slot is cleared (matching the "no entry == None"
/// invariant).
fn set_last_jwt_error_detail(err: HewJwtError, detail: &str) {
    if err == HewJwtError::None {
        hew_runtime::parse_error_slot::clear_error(
            hew_runtime::parse_error_slot::ErrorSlotKind::Jwt,
        );
    } else {
        let encoded = if detail.is_empty() {
            (err as i32).to_string()
        } else {
            format!("{}:{detail}", err as i32)
        };
        hew_runtime::parse_error_slot::set_error(
            hew_runtime::parse_error_slot::ErrorSlotKind::Jwt,
            encoded,
        );
    }
}

fn decode_jwt_slot(slot: &str) -> (HewJwtError, &str) {
    let (code_str, detail) = slot.split_once(':').unwrap_or((slot, ""));
    // The explicit `3 => TokenMalformed` arm documents the real discriminant
    // for that error; the `_` arm is the distinct fail-closed catch-all for a
    // poisoned slot. They intentionally share a body — keep both for clarity.
    #[allow(
        clippy::match_same_arms,
        reason = "explicit code-3 mapping and the fail-closed catch-all are intentionally distinct"
    )]
    match code_str.parse::<i32>().unwrap_or(-1) {
        1 => (HewJwtError::AlgorithmUnsupported, detail),
        2 => (HewJwtError::InvalidKey, detail),
        3 => (HewJwtError::TokenMalformed, detail),
        4 => (HewJwtError::SignatureInvalid, detail),
        5 => (HewJwtError::ClaimsExpired, detail),
        6 => (HewJwtError::AllocationFailure, detail),
        7 => (HewJwtError::ClaimsInvalid, detail),
        // Fail closed: a present slot only ever holds discriminants 1..=7 (the
        // `None` case clears the slot, so it returns early above). Any other
        // value here is a poisoned slot — an unparseable string, an out-of-range
        // code, or a stored `0`. Mapping it to `None` would read a swallowed
        // crypto error as success; surface `TokenMalformed` instead so a
        // poisoned slot never silently decodes to Ok.
        _ => (HewJwtError::TokenMalformed, "corrupted JWT error slot"),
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
    decode_jwt_slot(&s).0
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Return the last JWT error code recorded by the entry points below.
#[no_mangle]
pub extern "C" fn hew_jwt_last_error_code() -> i32 {
    last_jwt_error() as i32
}

/// Return the diagnostic detail string for the last JWT error recorded by the
/// entry points below.
///
/// Returns an owned managed string (release with `hew_string_drop`), or null
/// when no error detail is present.
#[no_mangle]
pub extern "C" fn hew_jwt_last_error() -> *mut HewString {
    let Some(s) =
        hew_runtime::parse_error_slot::get_error(hew_runtime::parse_error_slot::ErrorSlotKind::Jwt)
    else {
        return std::ptr::null_mut();
    };
    let (_, detail) = decode_jwt_slot(&s);
    if detail.is_empty() {
        std::ptr::null_mut()
    } else {
        string_from_str(detail)
    }
}

/// Encode a JWT, returning the token as a managed string.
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
    match jwt::encode(payload_str, secret_str, algo) {
        Ok(token) => {
            set_last_jwt_error_detail(HewJwtError::None, "");
            string_from_str(&token)
        }
        Err(err) => {
            set_last_jwt_error_detail(err.code, &err.detail);
            std::ptr::null_mut()
        }
    }
}

/// Decode and verify a JWT, returning its claims as a managed string.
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
    match jwt::decode(token_str, secret_str, algo, None) {
        Ok(json) => {
            set_last_jwt_error_detail(HewJwtError::None, "");
            string_from_str(&json)
        }
        Err(err) => {
            set_last_jwt_error_detail(err.code, &err.detail);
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
    match jwt::decode(token_str, secret_str, algo, Some((issuer, audience))) {
        Ok(json) => {
            set_last_jwt_error_detail(HewJwtError::None, "");
            string_from_str(&json)
        }
        Err(err) => {
            set_last_jwt_error_detail(err.code, &err.detail);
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
    match jwt::decode_insecure(token_str) {
        Ok(json) => {
            let result = string_from_str(&json);
            if result.is_null() {
                set_last_jwt_error_detail(
                    HewJwtError::AllocationFailure,
                    "failed to allocate managed JWT claims string",
                );
            } else {
                set_last_jwt_error_detail(HewJwtError::None, "");
            }
            result
        }
        Err(err) => {
            set_last_jwt_error_detail(err.code, &err.detail);
            std::ptr::null_mut()
        }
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
    jwt::validate(token_str, secret_str, algo, None).0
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
    jwt::validate(token_str, secret_str, algo, Some((issuer, audience))).0
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use base64::Engine as _;
    use hew_cabi::string::string_release;

    const PAYLOAD: &str = r#"{"sub":"user1","role":"admin","exp":4102444800}"#;
    const EXPIRED_PAYLOAD: &str = r#"{"sub":"user1","exp":1}"#;
    const SECRET: &str = "this secret is only for Hew tests and must never be used in production";
    const WRONG_SECRET: &str =
        "this different secret is only for tests and must never be used live";

    /// Copy and release a managed result, or `None` for a null result.
    unsafe fn take(ptr: *mut HewString) -> Option<String> {
        if ptr.is_null() {
            return None;
        }
        // SAFETY: the caller passes a live owned managed string.
        let text = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: the caller transfers this owner.
        unsafe { string_release(ptr) };
        Some(text)
    }

    /// Encode through the Hew wrapper and report the recorded error.
    fn encode(payload: &str, secret: &str, algo: i32) -> (Option<String>, HewJwtError) {
        let (payload, secret) = (ManagedString::new(payload), ManagedString::new(secret));
        // SAFETY: both managed strings are live for the call.
        let token = unsafe { take(hew_jwt_encode_hew(payload.as_ptr(), secret.as_ptr(), algo)) };
        (token, last_jwt_error())
    }

    /// Decode through the Hew wrapper and report the recorded error.
    fn decode(token: &str, secret: &str, algo: i32) -> (Option<String>, HewJwtError) {
        let (token, secret) = (ManagedString::new(token), ManagedString::new(secret));
        // SAFETY: both managed strings are live for the call.
        let claims = unsafe { take(hew_jwt_decode_hew(token.as_ptr(), secret.as_ptr(), algo)) };
        (claims, last_jwt_error())
    }

    fn mint_token(payload: &str, algo: i32) -> String {
        let (token, err) = encode(payload, SECRET, algo);
        assert_eq!(err, HewJwtError::None);
        token.expect("token")
    }

    /// Each supported algorithm round-trips its own tokens.
    #[test]
    fn every_algorithm_round_trips_encode_and_decode() {
        for algo in 0..=2 {
            let token = mint_token(PAYLOAD, algo);
            let (claims, err) = decode(&token, SECRET, algo);
            assert_eq!(err, HewJwtError::None, "algo {algo}");
            let claims: serde_json::Value = serde_json::from_str(&claims.unwrap()).unwrap();
            assert_eq!(claims["sub"], "user1");
            assert_eq!(claims["role"], "admin");
        }
    }

    #[test]
    fn encode_reports_algorithm_unsupported() {
        assert_eq!(
            encode(PAYLOAD, SECRET, 99),
            (None, HewJwtError::AlgorithmUnsupported)
        );
    }

    #[test]
    fn encode_reports_token_malformed_for_bad_payload() {
        assert_eq!(
            encode("not json", SECRET, 0),
            (None, HewJwtError::TokenMalformed)
        );
    }

    #[test]
    fn decode_classifies_each_failure() {
        let token = mint_token(PAYLOAD, 0);
        assert_eq!(
            decode(&token, SECRET, 99),
            (None, HewJwtError::AlgorithmUnsupported)
        );
        assert_eq!(
            decode("not-a-token", SECRET, 0),
            (None, HewJwtError::TokenMalformed)
        );
        assert_eq!(
            decode(&token, WRONG_SECRET, 0),
            (None, HewJwtError::SignatureInvalid)
        );
        let expired = mint_token(EXPIRED_PAYLOAD, 0);
        assert_eq!(
            decode(&expired, SECRET, 0),
            (None, HewJwtError::ClaimsExpired)
        );
    }

    /// The token header must match the algorithm requested by the caller.
    #[test]
    fn decode_rejects_token_signed_with_different_algorithm() {
        let token = mint_token(PAYLOAD, 1);
        assert_eq!(
            decode(&token, SECRET, 0),
            (None, HewJwtError::SignatureInvalid)
        );
    }

    /// RFC 7515 section 4.1.11: a signature over extensions the reader does
    /// not understand does not make the token valid.
    #[test]
    fn decode_rejects_unknown_critical_extensions() {
        let base64 = base64::engine::general_purpose::URL_SAFE_NO_PAD;
        for (header, expected) in [
            (r#"{"alg":"HS256"}"#, HewJwtError::None),
            (
                r#"{"alg":"HS256","crit":["bound"],"bound":"device-1"}"#,
                HewJwtError::TokenMalformed,
            ),
        ] {
            let signed = format!("{}.{}", base64.encode(header), base64.encode(PAYLOAD));
            let key = aws_lc_rs::hmac::Key::new(aws_lc_rs::hmac::HMAC_SHA256, SECRET.as_bytes());
            let signature = aws_lc_rs::hmac::sign(&key, signed.as_bytes());
            let token = format!("{signed}.{}", base64.encode(signature));
            assert_eq!(decode(&token, SECRET, 0).1, expected, "{header}");
        }
    }

    #[test]
    fn insecure_decode_skips_verification() {
        let token = ManagedString::new(mint_token(r#"{"sub":"user1","data":"hello"}"#, 0));
        // SAFETY: the token is a live managed string.
        let claims = unsafe { take(hew_jwt_decode_insecure(token.as_ptr())) }.unwrap();
        let claims: serde_json::Value = serde_json::from_str(&claims).unwrap();
        assert_eq!(claims["sub"], "user1");
        assert_eq!(claims["data"], "hello");
    }

    #[test]
    fn validate_distinguishes_valid_invalid_and_expired() {
        let token = ManagedString::new(mint_token(PAYLOAD, 0));
        let expired = ManagedString::new(mint_token(EXPIRED_PAYLOAD, 0));
        let secret = ManagedString::new(SECRET);
        let wrong_secret = ManagedString::new(WRONG_SECRET);
        // SAFETY: all managed strings are live for the calls below.
        unsafe {
            assert_eq!(hew_jwt_validate(token.as_ptr(), secret.as_ptr(), 0), 1);
            assert_eq!(
                hew_jwt_validate(token.as_ptr(), wrong_secret.as_ptr(), 0),
                0
            );
            assert_eq!(hew_jwt_validate(expired.as_ptr(), secret.as_ptr(), 0), -1);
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
            set_last_jwt_error_detail(variant, "test diagnostic detail");
            let recovered = last_jwt_error();
            assert_eq!(
                recovered, variant,
                "error variant {variant:?} did not round-trip through error slot"
            );
            // SAFETY: hew_jwt_last_error returns null or an owned managed string.
            let detail = unsafe { take(hew_jwt_last_error()) };
            if variant == HewJwtError::None {
                assert!(detail.is_none());
            } else {
                assert_eq!(detail.as_deref(), Some("test diagnostic detail"));
            }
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
