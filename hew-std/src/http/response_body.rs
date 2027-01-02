//! A response body, which a program reads on demand.
//!
//! [`Arrived`] decides what a read answers. On native targets [`Body`] drives
//! it from the connection; in a `wasm32` host `host_client.rs` does.

use std::sync::Arc;

use super::client::HttpFailure;

/// What a read of a body answers: bytes, none at the end of a stream of them.
pub(super) type Answer = Result<Arc<Vec<u8>>, HttpFailure>;

/// Answers a read from what arrived, or asks for more.
pub(super) type Ready = fn(&mut Arrived) -> Option<Answer>;

/// The longest chunk, so that a program knows what one may cost.
const MAX_CHUNK_BYTES: usize = 64 * 1024;

/// The part of a body that arrived.
#[derive(Debug)]
pub(super) struct Arrived {
    bytes: Arc<Vec<u8>>,
    /// How much of `bytes` chunks have delivered.
    delivered: usize,
    /// The length the peer announced, if it did.
    declared: Option<u64>,
    /// What `whole` allows.
    limit: usize,
    end: Option<Result<(), HttpFailure>>,
}

impl Arrived {
    pub fn new(declared: Option<u64>, limit: usize) -> Self {
        Self {
            bytes: Arc::default(),
            delivered: 0,
            declared,
            limit,
            end: None,
        }
    }

    pub fn push(&mut self, chunk: &[u8]) {
        Arc::make_mut(&mut self.bytes).extend_from_slice(chunk);
    }

    pub fn finish(&mut self, end: Result<(), HttpFailure>) {
        self.end = Some(end);
    }

    /// The whole body. It stays, so that it can be read again. One over the
    /// limit is refused at once if it was announced, and can still be streamed.
    pub fn whole(&mut self) -> Option<Answer> {
        let limit = self.limit;
        let refused = |why: &str| {
            Some(Err(HttpFailure::body_too_large(
                i64::try_from(limit).unwrap_or(i64::MAX),
                format!("failed to read response body: {why}"),
            )))
        };
        if self
            .declared
            .is_some_and(|len| len > u64::try_from(limit).unwrap_or(u64::MAX))
        {
            return refused("Content-Length exceeds limit");
        }
        if self.bytes.len() > limit {
            return refused("exceeds the 10 MiB limit");
        }
        let end = self.end.clone()?;
        Some(end.map(|()| Arc::clone(&self.bytes)))
    }

    /// The next chunk of what arrived; empty at the end of the body.
    pub fn chunk(&mut self) -> Option<Answer> {
        let rest = &self.bytes[self.delivered..];
        if !rest.is_empty() {
            if self.delivered == 0 && rest.len() <= MAX_CHUNK_BYTES {
                return Some(Ok(std::mem::take(&mut self.bytes)));
            }
            let chunk = rest[..rest.len().min(MAX_CHUNK_BYTES)].to_vec();
            self.delivered += chunk.len();
            return Some(Ok(Arc::new(chunk)));
        }
        if self.delivered != 0 {
            self.bytes = Arc::default();
            self.delivered = 0;
        }
        let end = self.end.clone()?;
        Some(end.map(|()| Arc::default()))
    }
}

#[cfg(not(target_family = "wasm"))]
pub(super) use native::Body;

#[cfg(not(target_family = "wasm"))]
mod native {
    use std::sync::Arc;

    use hew_runtime::async_io::library::LibraryOperation;
    use tokio::sync::{mpsc, Mutex};

    use super::{Answer, Arrived, Ready};
    use crate::http::client::{run_until_interrupted, HttpFailure};
    use crate::http::upload::Part;

    /// A body on its connection. Dropping it closes one that has more to send.
    #[derive(Debug, Clone)]
    pub(in crate::http) struct Body(Arc<Mutex<Reading>>);

    #[derive(Debug)]
    struct Reading {
        arrived: Arrived,
        incoming: Option<reqwest::Response>,
        /// The rest of a request body that the server did not wait for. Ending
        /// it would close the connection under this body.
        unsent: Option<mpsc::Sender<Part>>,
    }

    impl Body {
        pub fn arriving(response: reqwest::Response, limit: usize) -> Self {
            Self(Arc::new(Mutex::new(Reading {
                arrived: Arrived::new(response.content_length(), limit),
                incoming: Some(response),
                unsent: None,
            })))
        }

        /// A body that is already here.
        #[cfg(test)]
        pub fn of(bytes: &[u8]) -> Self {
            let mut arrived = Arrived::new(None, usize::MAX);
            arrived.push(bytes);
            arrived.finish(Ok(()));
            Self(Arc::new(Mutex::new(Reading {
                arrived,
                incoming: None,
                unsent: None,
            })))
        }

        /// Hold the connection open for a request whose body did not end.
        pub fn keep_open(&mut self, parts: mpsc::Sender<Part>) {
            if let Some(reading) = Arc::get_mut(&mut self.0) {
                reading.get_mut().unsent = Some(parts);
            }
        }

        /// Answer `operation` with what `ready` makes of the body. A read that
        /// its caller gives up keeps what arrived for the next one.
        pub fn read(self, operation: LibraryOperation<Answer>, ready: Ready) {
            let here = self
                .0
                .try_lock()
                .ok()
                .and_then(|mut reading| ready(&mut reading.arrived));
            match here {
                Some(answer) => operation.complete(answer),
                None => run_until_interrupted(operation, async move { self.receive(ready).await }),
            }
        }

        pub async fn receive(&self, ready: Ready) -> Answer {
            let mut reading = self.0.lock().await;
            let Reading {
                arrived, incoming, ..
            } = &mut *reading;
            loop {
                if let Some(answer) = ready(arrived) {
                    return answer;
                }
                let next = match incoming {
                    Some(response) => response.chunk().await,
                    None => Ok(None),
                };
                match next {
                    Ok(Some(chunk)) => arrived.push(&chunk),
                    Ok(None) => {
                        arrived.finish(Ok(()));
                        *incoming = None;
                    }
                    Err(error) => {
                        arrived.finish(Err(HttpFailure::from_reqwest(
                            &error,
                            format!("failed to read response body: {error}"),
                        )));
                        *incoming = None;
                    }
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chunks_split_what_arrived_and_then_ask_for_more() {
        let body: Vec<u8> = (0..=255).cycle().take(2 * MAX_CHUNK_BYTES + 1).collect();
        let mut arrived = Arrived::new(None, 16);
        for _ in 0..2 {
            arrived.push(&body);
            let mut read = Vec::new();
            while let Some(chunk) = arrived.chunk() {
                let chunk = chunk.unwrap();
                assert!((1..=MAX_CHUNK_BYTES).contains(&chunk.len()));
                read.extend_from_slice(&chunk);
            }
            assert_eq!(read, body);
        }
        arrived.push(b"end");
        arrived.finish(Ok(()));
        assert_eq!(**arrived.chunk().unwrap().as_ref().unwrap(), b"end");
        assert!(arrived.chunk().unwrap().unwrap().is_empty());
    }
}
