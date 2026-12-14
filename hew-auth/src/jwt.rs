//! HMAC JWT encoding and claim validation for all Hew targets.

use jsonwebtoken::{errors::ErrorKind, Algorithm, DecodingKey, EncodingKey, Header, Validation};

#[cfg(target_family = "wasm")]
mod hmac;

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
    #[cfg(target_family = "wasm")]
    hmac::install()?;
    Ok(())
}

fn validation_for(
    algorithm: Algorithm,
    policy: Option<(&str, &str)>,
) -> Result<Validation, HewJwtError> {
    let mut validation = Validation::new(algorithm);
    validation.leeway = 0;
    validation.validate_nbf = true;
    match policy {
        None => {}
        Some((issuer, audience)) if !issuer.is_empty() && !audience.is_empty() => {
            validation.set_required_spec_claims(&["exp", "iss", "aud"]);
            validation.set_issuer(&[issuer]);
            validation.set_audience(&[audience]);
        }
        _ => return Err(HewJwtError::ClaimsInvalid),
    }
    Ok(validation)
}

/// Sign a JSON payload using a supported HMAC algorithm.
///
/// # Errors
/// Rejects malformed JSON, unknown algorithms and short secrets.
pub fn encode(payload_str: &str, secret_str: &str, algo: i32) -> Result<String, HewJwtError> {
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

/// Verify a token and return its claims as JSON.
///
/// # Errors
/// Rejects an invalid signature, expiry or claim policy.
pub fn decode(
    token: &str,
    secret: &str,
    algo: i32,
    policy: Option<(&str, &str)>,
) -> Result<String, HewJwtError> {
    let claims = verify(token, secret, algo, policy)?;
    serde_json::to_string(&claims).map_err(|_| HewJwtError::TokenMalformed)
}

/// Inspect untrusted claims without verifying the signature or time claims.
///
/// # Errors
/// Returns a malformed token error when the token cannot be decoded.
pub fn decode_insecure(token: &str) -> Result<String, HewJwtError> {
    let data = jsonwebtoken::dangerous::insecure_decode::<serde_json::Value>(token)
        .map_err(|_| HewJwtError::TokenMalformed)?;
    serde_json::to_string(&data.claims).map_err(|_| HewJwtError::TokenMalformed)
}

/// Return the Hew validation status and the corresponding JWT error.
#[must_use]
pub fn validate(
    token: &str,
    secret: &str,
    algo: i32,
    policy: Option<(&str, &str)>,
) -> (i32, HewJwtError) {
    let error = verify(token, secret, algo, policy)
        .err()
        .unwrap_or(HewJwtError::None);
    let status = match error {
        HewJwtError::None => 1,
        HewJwtError::ClaimsExpired => -1,
        HewJwtError::AlgorithmUnsupported => -2,
        _ => 0,
    };
    (status, error)
}

fn verify(
    token_str: &str,
    secret_str: &str,
    algo: i32,
    policy: Option<(&str, &str)>,
) -> Result<serde_json::Value, HewJwtError> {
    let algorithm = algo_from_i32(algo).ok_or(HewJwtError::AlgorithmUnsupported)?;
    validate_hmac_secret(secret_str, algorithm)?;
    let key = DecodingKey::from_secret(secret_str.as_bytes());
    let validation = validation_for(algorithm, policy)?;
    // The browser timestamp is a cast from Date.getTime(). A missing or
    // invalid timestamp must not turn into a successful check at epoch zero.
    #[cfg(all(target_family = "wasm", target_os = "unknown"))]
    if jsonwebtoken::get_current_timestamp() == 0 {
        return Err(HewJwtError::ClaimsInvalid);
    }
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
    match policy {
        None if claims.get("aud").is_some() => Err(HewJwtError::ClaimsInvalid),
        Some((issuer, _))
            if claims.get("iss").and_then(serde_json::Value::as_str) == Some(issuer) =>
        {
            Ok(claims)
        }
        None => Ok(claims),
        _ => Err(HewJwtError::ClaimsInvalid),
    }
}
