//! Authentication primitives shared by the standard library and browser VM.
//! Hosts supply fresh password salts. JWT verification reads the host clock.

#![forbid(unsafe_code)]

pub mod jwt;
pub mod password;
