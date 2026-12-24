//! What an observer knows about a running Hew program, without a user
//! interface: it reads the Observe endpoints of one or more processes and
//! joins their answers into actors, waits, message paths and crashes.

#[cfg(feature = "client")]
pub mod client;
pub mod demo;
#[cfg(all(unix, feature = "client"))]
pub mod discovery;
pub mod events;
pub mod map;
#[cfg(feature = "client")]
pub mod program;
#[cfg(feature = "client")]
pub mod session;
pub mod system;
#[cfg(feature = "client")]
pub mod trace;
