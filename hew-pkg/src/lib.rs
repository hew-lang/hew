//! The Hew package manager, consumed as a library by the `hew` CLI.
//!
//! Exposes the package-manager command surface (`cli`) plus the core types so
//! that integration tests in `tests/` can construct a `RegistryClient` and
//! interact with it against a mock server.

pub mod client;
pub mod config;
pub mod credentials;
pub mod failure;
pub mod format;
pub mod generate;
pub mod index;
pub mod manifest;
pub mod native;
pub mod native_prebuilt;
pub mod project;
pub mod publish;
pub mod registry;
pub mod resolver;
pub mod signing;
pub mod tarball;
pub mod trust;
pub mod trusted;
pub mod workspace;

pub mod cli;

mod atomic_fs;
mod checksum;
mod lockfile;
mod native_archive;
mod package_fs;
mod package_name;
mod paths;
