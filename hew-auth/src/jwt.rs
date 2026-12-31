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

/// Structured JWT failure carrying a C ABI tag and non-secret diagnostic detail.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct JwtErrorDetail {
    pub code: HewJwtError,
    pub detail: String,
}

impl JwtErrorDetail {
    #[must_use]
    pub fn new(code: HewJwtError, detail: impl Into<String>) -> Self {
        Self {
            code,
            detail: detail.into(),
        }
    }

    #[must_use]
    pub fn none() -> Self {
        Self {
            code: HewJwtError::None,
            detail: String::new(),
        }
    }
}

fn classify_jwt_error(err: &jsonwebtoken::errors::Error) -> JwtErrorDetail {
    let kind = err.kind();
    let (code, detail) = match kind {
        ErrorKind::InvalidEcdsaKey
        | ErrorKind::InvalidEddsaKey
        | ErrorKind::InvalidRsaKey(_)
        | ErrorKind::RsaFailedSigning
        | ErrorKind::Signing(_)
        | ErrorKind::InvalidKeyFormat
        | ErrorKind::Provider(_) => (HewJwtError::InvalidKey, err.to_string()),
        ErrorKind::InvalidAlgorithmName | ErrorKind::MissingAlgorithm => {
            (HewJwtError::AlgorithmUnsupported, err.to_string())
        }
        ErrorKind::InvalidSignature => (
            HewJwtError::SignatureInvalid,
            "token signature does not match".to_owned(),
        ),
        ErrorKind::InvalidAlgorithm => (
            HewJwtError::SignatureInvalid,
            "token header algorithm does not match expected algorithm".to_owned(),
        ),
        ErrorKind::ExpiredSignature => (
            HewJwtError::ClaimsExpired,
            "token has expired (exp claim in the past)".to_owned(),
        ),
        ErrorKind::MissingRequiredClaim(claim) => (
            HewJwtError::ClaimsInvalid,
            format!("missing required claim '{claim}'"),
        ),
        ErrorKind::InvalidClaimFormat(claim) => (
            HewJwtError::ClaimsInvalid,
            format!("invalid format for claim '{claim}'"),
        ),
        ErrorKind::InvalidIssuer => (
            HewJwtError::ClaimsInvalid,
            "token issuer (iss) does not match expected policy".to_owned(),
        ),
        ErrorKind::InvalidAudience => (
            HewJwtError::ClaimsInvalid,
            "token audience (aud) does not match expected policy".to_owned(),
        ),
        ErrorKind::InvalidSubject => (
            HewJwtError::ClaimsInvalid,
            "token subject (sub) does not match expected policy".to_owned(),
        ),
        ErrorKind::ImmatureSignature => (
            HewJwtError::ClaimsInvalid,
            "token is not yet valid (nbf claim in the future)".to_owned(),
        ),
        _ => (HewJwtError::TokenMalformed, err.to_string()),
    };
    JwtErrorDetail::new(code, detail)
}

fn validate_hmac_secret(secret: &str, algorithm: Algorithm) -> Result<(), JwtErrorDetail> {
    let minimum = match algorithm {
        Algorithm::HS256 => 32,
        Algorithm::HS384 => 48,
        Algorithm::HS512 => 64,
        _ => {
            return Err(JwtErrorDetail::new(
                HewJwtError::AlgorithmUnsupported,
                format!("unsupported HMAC algorithm {algorithm:?}"),
            ))
        }
    };
    if secret.len() < minimum {
        return Err(JwtErrorDetail::new(
            HewJwtError::InvalidKey,
            format!(
                "{algorithm:?} secret must be at least {minimum} bytes (got {})",
                secret.len()
            ),
        ));
    }
    #[cfg(target_family = "wasm")]
    hmac::install().map_err(|code| {
        JwtErrorDetail::new(code, "JWT HMAC crypto provider initialization failed")
    })?;
    Ok(())
}

fn validation_for(
    algorithm: Algorithm,
    policy: Option<(&str, &str)>,
) -> Result<Validation, JwtErrorDetail> {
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
        _ => {
            return Err(JwtErrorDetail::new(
                HewJwtError::ClaimsInvalid,
                "issuer and audience policy values must be non-empty",
            ))
        }
    }
    Ok(validation)
}

/// Sign a JSON payload using a supported HMAC algorithm.
///
/// # Errors
/// Rejects malformed JSON, unknown algorithms and short secrets.
pub fn encode(payload_str: &str, secret_str: &str, algo: i32) -> Result<String, JwtErrorDetail> {
    let algorithm = algo_from_i32(algo).ok_or_else(|| {
        JwtErrorDetail::new(
            HewJwtError::AlgorithmUnsupported,
            format!("unsupported JWT algorithm code {algo}"),
        )
    })?;
    validate_hmac_secret(secret_str, algorithm)?;
    let claims: serde_json::Value = serde_json::from_str(payload_str).map_err(|err| {
        JwtErrorDetail::new(
            HewJwtError::TokenMalformed,
            format!("invalid JSON claims payload: {err}"),
        )
    })?;

    jsonwebtoken::encode(
        &Header::new(algorithm),
        &claims,
        &EncodingKey::from_secret(secret_str.as_bytes()).map_err(|err| classify_jwt_error(&err))?,
    )
    .map_err(|err| classify_jwt_error(&err))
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
) -> Result<String, JwtErrorDetail> {
    let claims = verify(token, secret, algo, policy)?;
    serde_json::to_string(&claims).map_err(|err| {
        JwtErrorDetail::new(
            HewJwtError::TokenMalformed,
            format!("failed to serialize JWT claims: {err}"),
        )
    })
}

/// Inspect untrusted claims without verifying the signature or time claims.
///
/// # Errors
/// Returns a malformed token error when the token cannot be decoded.
pub fn decode_insecure(token: &str) -> Result<String, JwtErrorDetail> {
    let data = jsonwebtoken::dangerous::insecure_decode::<serde_json::Value>(token)
        .map_err(|err| JwtErrorDetail::new(HewJwtError::TokenMalformed, err.to_string()))?;
    serde_json::to_string(&data.claims).map_err(|err| {
        JwtErrorDetail::new(
            HewJwtError::TokenMalformed,
            format!("failed to serialize JWT claims: {err}"),
        )
    })
}

/// Return the Hew validation status and the corresponding JWT error detail.
#[must_use]
pub fn validate(
    token: &str,
    secret: &str,
    algo: i32,
    policy: Option<(&str, &str)>,
) -> (i32, JwtErrorDetail) {
    let error = verify(token, secret, algo, policy)
        .err()
        .unwrap_or_else(JwtErrorDetail::none);
    let status = match error.code {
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
) -> Result<serde_json::Value, JwtErrorDetail> {
    let algorithm = algo_from_i32(algo).ok_or_else(|| {
        JwtErrorDetail::new(
            HewJwtError::AlgorithmUnsupported,
            format!("unsupported JWT algorithm code {algo}"),
        )
    })?;
    validate_hmac_secret(secret_str, algorithm)?;
    let key =
        DecodingKey::from_secret(secret_str.as_bytes()).map_err(|err| classify_jwt_error(&err))?;
    let validation = validation_for(algorithm, policy)?;
    // The browser timestamp is a cast from Date.getTime(). A missing or
    // invalid timestamp must not turn into a successful check at epoch zero.
    #[cfg(all(target_family = "wasm", target_os = "unknown"))]
    if jsonwebtoken::get_current_timestamp() == 0 {
        return Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "host wall clock returned epoch zero",
        ));
    }
    let data = jsonwebtoken::decode::<serde_json::Value>(token_str, &key, &validation)
        .map_err(|err| classify_jwt_error(&err))?;
    let claims = data.claims;
    if claims.get("sub").is_some_and(|value| !value.is_string()) {
        return Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "claim 'sub' must be a string",
        ));
    }
    if claims.get("iss").is_some_and(|value| !value.is_string()) {
        return Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "claim 'iss' must be a string",
        ));
    }
    if claims.get("aud").is_some_and(|value| {
        !value.is_string()
            && !value
                .as_array()
                .is_some_and(|values| values.iter().all(serde_json::Value::is_string))
    }) {
        return Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "claim 'aud' must be a string or array of strings",
        ));
    }
    match policy {
        None if claims.get("aud").is_some() => Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "token carries an 'aud' claim and must be decoded with decode_with_policy",
        )),
        Some((issuer, _))
            if claims.get("iss").and_then(serde_json::Value::as_str) == Some(issuer) =>
        {
            Ok(claims)
        }
        None => Ok(claims),
        _ => Err(JwtErrorDetail::new(
            HewJwtError::ClaimsInvalid,
            "token issuer (iss) does not match expected policy",
        )),
    }
}
