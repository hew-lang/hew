//! Shared event loop for HTTP connections and WebSocket closing handshakes.

use std::io;
use std::sync::Mutex;

use tokio::runtime::{Builder, Runtime};

static RUNTIME: Mutex<Option<&'static Runtime>> = Mutex::new(None);

/// The process's native network event loop, started by its first use. Its threads never
/// run the program's code and end with the process.
pub(crate) fn runtime() -> io::Result<&'static Runtime> {
    let mut started = RUNTIME
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some(runtime) = *started {
        return Ok(runtime);
    }
    let runtime = Builder::new_multi_thread()
        .worker_threads(2)
        .thread_name("hew-network")
        .enable_all()
        .build()?;
    Ok(started.insert(Box::leak(Box::new(runtime))))
}
