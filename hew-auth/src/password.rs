//! Argon2id password hashing and PHC verification with caller-supplied salts.

use argon2::{
    password_hash, Algorithm, Argon2, Params, PasswordHash, PasswordHasher, PasswordVerifier,
    Version,
};

/// Categorized password error tag shared across native, WASI, and browser hosts.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PasswordErrorKind {
    None = 0,
    MalformedHash = 1,
    InvalidCost = 2,
    HashFailed = 3,
    EntropyUnavailable = 4,
}

/// Structured password hashing/verification failure carrying a category and diagnostic reason.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PasswordAuthError {
    pub kind: PasswordErrorKind,
    pub detail: String,
}

impl PasswordAuthError {
    #[must_use]
    pub fn new(kind: PasswordErrorKind, detail: impl Into<String>) -> Self {
        Self {
            kind,
            detail: detail.into(),
        }
    }
}

/// Both the custom cost and an incoming PHC string can request expensive work.
/// Both hosts enforce finite bounds before Argon2 allocates memory.
#[derive(Clone, Copy, Debug)]
pub enum WorkLimit {
    Host,
    Browser,
}

impl WorkLimit {
    /// Maximum Argon2 memory cost (KiB) permitted on native/WASI hosts (1 GiB).
    pub const HOST_MAX_M_COST: u32 = 1024 * 1024;
    /// Maximum Argon2 iteration count permitted on native/WASI hosts.
    pub const HOST_MAX_T_COST: u32 = 100;
    /// Maximum Argon2 parallelism (lanes) permitted on native/WASI hosts.
    pub const HOST_MAX_P_COST: u32 = 16;

    fn permits(self, params: &Params) -> bool {
        match self {
            // Generous host ceiling to stop untrusted PHC strings or extreme
            // custom costs from triggering unbounded allocations or CPU stalls.
            Self::Host => {
                params.m_cost() <= Self::HOST_MAX_M_COST
                    && params.t_cost() <= Self::HOST_MAX_T_COST
                    && params.p_cost() <= Self::HOST_MAX_P_COST
            }
            // Accept the Hew defaults and up to ten passes, limiting any one
            // synchronous browser call to 64 MiB and four lanes.
            Self::Browser => {
                params.m_cost() <= 64 * 1024 && params.t_cost() <= 10 && params.p_cost() <= 4
            }
        }
    }

    /// Hash using a fresh, independent 16-byte salt from the host CSPRNG.
    ///
    /// # Errors
    /// Returns [`PasswordAuthError`] preserving the Argon2 or parameter failure reason.
    pub fn hash(
        self,
        password: &str,
        salt: &[u8; 16],
        cost: Option<i32>,
    ) -> Result<String, PasswordAuthError> {
        let iterations = match cost {
            Some(value) => u32::try_from(value).map_err(|_| {
                PasswordAuthError::new(
                    PasswordErrorKind::InvalidCost,
                    format!("password cost {value} must be a positive integer"),
                )
            })?,
            None => Params::DEFAULT_T_COST,
        };
        let params = Params::new(
            Params::DEFAULT_M_COST,
            iterations,
            Params::DEFAULT_P_COST,
            None,
        )
        .map_err(|err| {
            let kind = if cost.is_some() && matches!(err, argon2::Error::TimeTooSmall) {
                PasswordErrorKind::InvalidCost
            } else {
                PasswordErrorKind::HashFailed
            };
            PasswordAuthError::new(kind, err.to_string())
        })?;
        if !self.permits(&params) {
            return Err(PasswordAuthError::new(
                PasswordErrorKind::InvalidCost,
                "password hashing parameters exceed work limit",
            ));
        }
        let hasher = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
        let hash = hasher
            .hash_password_with_salt(password.as_bytes(), salt)
            .map_err(|err| {
                PasswordAuthError::new(PasswordErrorKind::HashFailed, err.to_string())
            })?;
        Ok(hash.to_string())
    }

    /// Verify `password` against a PHC-format `hash`.
    ///
    /// # Errors
    /// Returns [`PasswordAuthError`] when the PHC string is malformed, exceeds
    /// the host work limit, or Argon2 verification fails internally.
    pub fn verify(self, password: &str, hash: &str) -> Result<bool, PasswordAuthError> {
        let parsed = PasswordHash::new(hash).map_err(|err| {
            PasswordAuthError::new(PasswordErrorKind::MalformedHash, err.to_string())
        })?;
        if parsed.salt.is_none() {
            return Err(PasswordAuthError::new(
                PasswordErrorKind::MalformedHash,
                "PHC hash is missing salt",
            ));
        }
        if parsed.hash.is_none() {
            return Err(PasswordAuthError::new(
                PasswordErrorKind::MalformedHash,
                "PHC hash is missing output digest",
            ));
        }
        let params = Params::try_from(&parsed).map_err(|err| {
            PasswordAuthError::new(PasswordErrorKind::MalformedHash, err.to_string())
        })?;
        if !self.permits(&params) {
            return Err(PasswordAuthError::new(
                PasswordErrorKind::HashFailed,
                "PHC hash parameters exceed work limit",
            ));
        }
        match Argon2::default().verify_password(password.as_bytes(), &parsed) {
            Ok(()) => Ok(true),
            Err(password_hash::Error::PasswordInvalid) => Ok(false),
            Err(password_hash::Error::Crypto) => Err(PasswordAuthError::new(
                PasswordErrorKind::HashFailed,
                "Argon2 cryptographic verification failed",
            )),
            Err(err) => Err(PasswordAuthError::new(
                PasswordErrorKind::MalformedHash,
                err.to_string(),
            )),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const TEST_SALT: [u8; 16] = [0x42; 16];

    #[test]
    fn host_rejects_extreme_phc_costs_before_allocating() {
        let extreme_mem =
            "$argon2id$v=19$m=2097152,t=1,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
        let extreme_time =
            "$argon2id$v=19$m=19456,t=101,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
        let extreme_lanes =
            "$argon2id$v=19$m=19456,t=1,p=17$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";

        for phc in [extreme_mem, extreme_time, extreme_lanes] {
            let err = WorkLimit::Host
                .verify("secret", phc)
                .expect_err("extreme PHC parameters must be rejected");
            assert_eq!(err.kind, PasswordErrorKind::HashFailed);
            assert!(
                err.detail.contains("work limit"),
                "expected work-limit error, got `{}`",
                err.detail
            );
        }
    }

    #[test]
    fn host_rejects_extreme_custom_cost() {
        let err = WorkLimit::Host
            .hash("secret", &TEST_SALT, Some(101))
            .expect_err("t_cost above HOST_MAX_T_COST must be rejected");
        assert_eq!(err.kind, PasswordErrorKind::InvalidCost);
        assert!(err.detail.contains("work limit"));
    }

    #[test]
    fn host_accepts_default_parameters() {
        let hashed = WorkLimit::Host
            .hash("secret", &TEST_SALT, None)
            .expect("default parameters must succeed");
        assert!(WorkLimit::Host
            .verify("secret", &hashed)
            .expect("verification must succeed"));
    }
}
