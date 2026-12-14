//! Argon2id password hashing and PHC verification with caller-supplied salts.

use argon2::{
    password_hash, Algorithm, Argon2, Params, PasswordHash, PasswordHasher, PasswordVerifier,
    Version,
};

/// Both the custom cost and an incoming PHC string can request expensive work.
/// The synchronous VM bridge needs a finite budget before Argon2 allocates.
#[derive(Clone, Copy, Debug)]
pub enum WorkLimit {
    Host,
    Browser,
}

impl WorkLimit {
    fn permits(self, params: &Params) -> bool {
        match self {
            Self::Host => true,
            // Accept the Hew defaults and up to ten passes, limiting any one
            // synchronous browser call to 64 MiB and four lanes.
            Self::Browser => {
                params.m_cost() <= 64 * 1024 && params.t_cost() <= 10 && params.p_cost() <= 4
            }
        }
    }

    /// Hash using a fresh, independent 16-byte salt from the host CSPRNG.
    #[must_use]
    pub fn hash(self, password: &str, salt: &[u8; 16], cost: Option<i32>) -> Option<String> {
        let iterations = match cost {
            Some(value) => u32::try_from(value).ok()?,
            None => Params::DEFAULT_T_COST,
        };
        let params = Params::new(
            Params::DEFAULT_M_COST,
            iterations,
            Params::DEFAULT_P_COST,
            None,
        )
        .ok()?;
        if !self.permits(&params) {
            return None;
        }
        let hasher = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
        let hash = hasher
            .hash_password_with_salt(password.as_bytes(), salt)
            .ok()?;
        Some(hash.to_string())
    }

    /// Return the Hew status for a match (1), mismatch (0) or unreadable hash (-1).
    #[must_use]
    pub fn verify(self, password: &str, hash: &str) -> i32 {
        let Ok(parsed) = PasswordHash::new(hash) else {
            return -1;
        };
        if parsed.salt.is_none()
            || parsed.hash.is_none()
            || !Params::try_from(&parsed).is_ok_and(|params| self.permits(&params))
        {
            return -1;
        }
        match Argon2::default().verify_password(password.as_bytes(), &parsed) {
            Ok(()) => 1,
            Err(password_hash::Error::PasswordInvalid) => 0,
            Err(_) => -1,
        }
    }
}
