//! A joining node supplies one portable transform and shares a batch with
//! an already running processor. The peer grants this node exclusive control.
//! Each process provides its own delivery service and owns its own guest state.

use std::io::Read as _;
use std::path::PathBuf;
use std::sync::Arc;

use clap::Parser;
use hew_live::component::{host, network};
use serde_json::json;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

#[derive(Parser)]
struct Batch {
    /// The authorized processor's address and authenticated identity.
    #[arg(long)]
    endpoint: String,
    #[arg(long)]
    node: String,
    /// A portable router built by hew-live-node build.
    #[arg(long)]
    component: PathBuf,
    /// Sensor labels in input order.
    #[arg(required = true, allow_hyphen_values = true)]
    labels: Vec<String>,
}

struct Local;
impl host::Services for Local {
    fn destination(&self, source: String) -> host::ServiceCall<Option<String>> {
        Box::pin(async move { Ok(Some(source)) })
    }

    fn emit(&self, message: host::Delivery) -> host::ServiceCall<()> {
        Box::pin(async move {
            println!(
                "{}",
                json!({"local": message.destination, "body": message.body})
            );
            Ok(())
        })
    }
}

async fn share(client: &network::Client, batch: &Batch, local: &host::Deployment) -> Result<()> {
    let local_status = local.status().await;
    let digest = local_status.digest;
    let remote = client.status().await?;
    let uploaded = remote.epoch == 0;
    let remote_status = if uploaded {
        // Preparation alone cannot change the active deployment. Compare
        // what the peer received with the local guest before committing it.
        let received = client.prepare(batch.component.clone()).await?;
        if received != network::format_digest(digest) {
            return Err("component changed during transfer".into());
        }
        let receipt = client.replace(received, remote.epoch, 10_000).await?;
        if receipt.status.digest != digest {
            return Err("peer activated a different component".into());
        }
        receipt.status
    } else if remote.digest != digest {
        return Err("peer already runs a different transform".into());
    } else {
        remote
    };
    println!(
        "{}",
        json!({"digest": network::format_digest(digest), "uploaded": uploaded})
    );

    // At most one job per processor at a time. Drain both replies even
    // after a fault. A lost reply does not authorize repeating a delivery.
    let mut jobs = batch
        .labels
        .iter()
        .enumerate()
        .map(|(i, label)| host::Event {
            source: format!("sample-{i}"),
            body: label.clone(),
        });
    while let Some(first) = jobs.next() {
        if let Some(second) = jobs.next() {
            let (a, b) = tokio::join!(
                client.route_at(remote_status, first),
                local.route_at(local_status, second)
            );
            println!(
                "{}",
                json!({"remote_accepted": a?.ok_or("peer activation changed")?, "local_accepted": b?})
            );
        } else {
            println!(
                "{}",
                json!({"remote_accepted": client.route_at(remote_status, first).await?.ok_or("peer activation changed")?})
            );
        }
    }
    Ok(())
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let batch = Batch::parse();
    let runtime = PathBuf::from(std::env::var("HEW_LIVE_RUNTIME")?);
    let transport = PathBuf::from(std::env::var("HEW_LIVE_NODE_MODULE")?);
    let module = network::Module::read(&transport)?;
    let host = Arc::new(host::Host::new(Arc::new(Local))?);
    let mut bytes = Vec::new();
    std::fs::File::open(&batch.component)?
        .take((host.policy().max_component_bytes as u64).saturating_add(1))
        .read_to_end(&mut bytes)?;
    let prepared = host.prepare(&bytes)?;
    drop(bytes);
    // SAFETY: The operator selects both trusted native files from the
    // same local SDK. Only the portable component travels over the wire.
    let client = unsafe {
        network::Client::connect(runtime, module, batch.endpoint.clone(), batch.node.clone())
            .await?
    };
    let result = match host
        .activate(prepared, host::Snapshot { accepted: 0 })
        .await
    {
        Ok(local) => {
            let result = share(&client, &batch, &local).await;
            let cleanup = local.dispose().await;
            result.and_then(|()| Ok(cleanup??))
        }
        Err(error) => Err(error.into()),
    };
    let close = client.close().await;
    result.and(close)
}
