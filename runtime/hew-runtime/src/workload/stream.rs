//! Consume `FetchX509SVID` directly so CRLs and identity withdrawal are part of
//! the same atomic revision. Only the selected trust domain is admitted.

use super::{agent, invalid, io, watch, Arc, Duration, Material, SpiffeId};
use std::path::{Path, PathBuf};
use tonic::codegen::http::uri::PathAndQuery;
use zeroize::Zeroize;

#[derive(prost::Message)]
pub(super) struct Update {
    #[prost(message, repeated, tag = "1")]
    pub svids: Vec<Svid>,
    #[prost(bytes = "vec", repeated, tag = "2")]
    pub crls: Vec<Vec<u8>>,
}

#[derive(prost::Message)]
#[prost(skip_debug)]
pub(super) struct Svid {
    #[prost(string, tag = "1")]
    pub spiffe_id: String,
    #[prost(bytes = "vec", tag = "2")]
    pub chain: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub key: Vec<u8>,
    #[prost(bytes = "vec", tag = "4")]
    pub bundle: Vec<u8>,
}

impl std::fmt::Debug for Svid {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Svid")
            .field("spiffe_id", &self.spiffe_id)
            .finish_non_exhaustive()
    }
}

impl Drop for Svid {
    fn drop(&mut self) {
        self.key.zeroize();
    }
}

type Revision = Option<Arc<Material>>;
const STARTUP: Duration = Duration::from_secs(5);

pub(super) fn subscribe(endpoint: PathBuf, id: SpiffeId) -> io::Result<watch::Receiver<Revision>> {
    let (sender, receiver) = watch::channel(None);
    let (ready, initial) = std::sync::mpsc::sync_channel(1);
    std::thread::Builder::new()
        .name("hew-spiffe".into())
        .spawn(move || {
            let Ok(rt) = tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()
            else {
                return;
            };
            rt.block_on(async {
                let mut backoff = Duration::from_millis(200);
                let mut startup = Some(ready);
                loop {
                    tokio::select! {
                        () = sender.closed() => return,
                        () = follow(&endpoint, &id, &sender, &mut startup, &mut backoff) => {}
                    }
                    sender.send_replace(None);
                    tokio::select! {
                        () = sender.closed() => return,
                        () = tokio::time::sleep(backoff) => {}
                    }
                    backoff = (2 * backoff).min(STARTUP);
                }
            });
        })?;
    initial
        .recv_timeout(STARTUP)
        .map_err(|_| invalid("SPIFFE agent unavailable"))??;
    Ok(receiver)
}

async fn follow(
    endpoint: &Path,
    id: &SpiffeId,
    sender: &watch::Sender<Revision>,
    startup: &mut Option<std::sync::mpsc::SyncSender<io::Result<()>>>,
    backoff: &mut Duration,
) {
    let Ok(channel) = agent::connect(endpoint).await else {
        return;
    };
    let mut client = tonic::client::Grpc::new(channel);
    if client.ready().await.is_err() {
        return;
    }
    let mut request = tonic::Request::new(());
    request.metadata_mut().insert(
        "workload.spiffe.io",
        tonic::metadata::MetadataValue::from_static("true"),
    );
    let path = PathAndQuery::from_static("/SpiffeWorkloadAPI/FetchX509SVID");
    let codec = tonic_prost::ProstCodec::<(), Update>::default();
    let Ok(response) = client.server_streaming(request, path, codec).await else {
        return;
    };
    let mut updates = response.into_inner();
    while let Ok(Some(update)) = updates.message().await {
        let revision = Material::new(id, &update);
        let status = revision.as_ref().map(|_| ()).map_err(invalid_update);
        publish(sender, revision.ok());
        if let Some(ready) = startup.take() {
            let _ = ready.send(status);
        }
        *backoff = Duration::from_millis(200);
    }
}

/// Preserve a trust revision through renewals only. After a gap or a trust
/// change even a peer that missed the intervening update must reconnect.
pub(super) fn publish(sender: &watch::Sender<Revision>, next: Option<Material>) {
    sender.send_modify(|current| {
        *current = next.map(|mut material| {
            if let Some(previous) = current.as_ref() {
                if previous.expires > super::UnixTime::now().as_secs()
                    && previous.trust == material.trust
                {
                    material.trust = previous.trust.clone();
                }
            }
            Arc::new(material)
        });
    });
}

fn invalid_update(error: &io::Error) -> io::Error {
    io::Error::new(error.kind(), error.to_string())
}
