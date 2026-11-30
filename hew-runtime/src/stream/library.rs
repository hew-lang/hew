//! Sinks whose items a native library takes on a thread of its own.

use std::sync::Arc;

use super::{channel_sink_ptr, HewSink};
use crate::channel_core::ChannelCore;
use crate::shutdown::HostSource;

/// The read half of a library sink. Its thread takes each item's content, and
/// dropping it closes the sink to its senders.
#[derive(Debug)]
pub struct ContentReader {
    core: Arc<ChannelCore>,
    /// Taking an item can wake a sender.
    _source: HostSource,
}

/// Closes a library sink from another thread.
#[derive(Clone, Debug)]
pub struct ContentCloser(Arc<ChannelCore>);

/// A producer crashed while it held the sink, so the content is incomplete.
#[derive(Debug)]
pub struct ProducerFault;

/// A sink of `capacity` content items and the half that reads them.
#[must_use]
pub fn content_sink(capacity: usize) -> (*mut HewSink, ContentReader) {
    let core = Arc::new(ChannelCore::new(capacity));
    let reader = ContentReader {
        core: Arc::clone(&core),
        _source: HostSource::register(),
    };
    (channel_sink_ptr(core), reader)
}

impl ContentReader {
    /// Wait for the next item; `None` once every sender finished or the sink
    /// was closed.
    ///
    /// # Errors
    /// Returns an error once a producer that crashed has left no item.
    pub fn recv(&self) -> Result<Option<Vec<u8>>, ProducerFault> {
        self.core.blocking_take().map_err(|_| ProducerFault)
    }

    /// A handle that closes this sink.
    #[must_use]
    pub fn closer(&self) -> ContentCloser {
        ContentCloser(Arc::clone(&self.core))
    }
}

impl Drop for ContentReader {
    fn drop(&mut self) {
        self.core.close_stream();
    }
}

impl ContentCloser {
    /// Refuse later sends as closed, and end the reader's wait.
    pub fn close(&self) {
        self.0.close_stream();
    }
}
