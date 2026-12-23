//! What an observer knows about a running Hew program, without a user
//! interface: it reads the Observe endpoints of one or more processes and
//! joins their answers into actors, waits, message paths and crashes.

pub mod client;
#[cfg(unix)]
pub mod discovery;
pub mod events;
pub mod map;
pub mod program;
pub mod session;
pub mod system;
pub mod trace;
