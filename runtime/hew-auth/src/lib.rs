//! Authentication primitives used by the standard library.
//! Hosts supply fresh password salts. JWT verification reads the host clock.

#![forbid(unsafe_code)]

pub mod jwt;
pub mod password;
