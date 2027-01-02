//! A progress message, with a button to cancel, for a request that runs long.

use std::future::Future;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::Duration;

use tokio::sync::{broadcast, oneshot};
use tower_lsp_server::ls_types::{NumberOrString, WorkDoneProgressCancelParams};

use super::HewLanguageServer;

/// A shorter request ends before a message about it could be read.
const QUIET: Duration = Duration::from_secs(1);

#[derive(Debug)]
pub(super) struct Progress {
    /// Whether the editor can show a message that the server starts.
    pub(super) supported: AtomicBool,
    next: AtomicU64,
    cancelled: broadcast::Sender<NumberOrString>,
}

impl Default for Progress {
    fn default() -> Self {
        Self {
            supported: AtomicBool::new(false),
            next: AtomicU64::new(0),
            cancelled: broadcast::channel(16).0,
        }
    }
}

impl HewLanguageServer {
    /// Run `work`, and show `title` while it lasts. `None` when the user
    /// cancels the message; `work` is dropped then.
    pub(super) async fn with_progress<T>(
        &self,
        title: String,
        work: impl Future<Output = T>,
    ) -> Option<T> {
        if !self.progress.supported.load(Ordering::Relaxed) {
            return Some(work.await);
        }
        let number = self.progress.next.fetch_add(1, Ordering::Relaxed);
        let token = NumberOrString::String(format!("hew-{number}"));
        let mut cancelled = self.progress.cancelled.subscribe();
        // The editor can also drop this whole request. The message is a task
        // of its own so that it still ends then, when `_running` goes.
        let (_running, mut ended) = oneshot::channel::<()>();
        let client = self.client.clone();
        let shown = token.clone();
        tokio::spawn(async move {
            let start = async {
                tokio::time::sleep(QUIET).await;
                client.create_work_done_progress(shown.clone()).await
            };
            let started = tokio::select! {
                started = start => started,
                _ = &mut ended => return,
            };
            if started.is_ok() {
                let message = client.progress(shown, title).with_cancel_button();
                let message = message.begin().await;
                let _ = ended.await;
                message.finish().await;
            }
        });
        let stopped = async {
            loop {
                match cancelled.recv().await {
                    Ok(stopped) if stopped == token => return,
                    Ok(_) | Err(broadcast::error::RecvError::Lagged(_)) => {}
                    Err(broadcast::error::RecvError::Closed) => std::future::pending().await,
                }
            }
        };
        tokio::select! {
            result = work => Some(result),
            () = stopped => None,
        }
    }

    pub(crate) fn cancel_progress(
        &self,
        params: WorkDoneProgressCancelParams,
    ) -> std::future::Ready<()> {
        // Nobody listens when no request is running.
        let _ = self.progress.cancelled.send(params.token);
        std::future::ready(())
    }
}
