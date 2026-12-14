//! Native node adapter for the portable component host.

use std::io::{BufRead, Read, Write};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use clap::{Args, Parser, Subcommand};
use hew_live::component::{build, cache::ArtifactCache, host, network};
use serde::Deserialize;
use serde_json::{json, Value};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

#[derive(Parser)]
struct Options {
    #[command(subcommand)]
    command: Operation,
}

#[derive(Args, Clone)]
struct Native {
    #[arg(long)]
    module: Option<PathBuf>,
    #[arg(long)]
    runtime: Option<PathBuf>,
}

impl Native {
    fn module(&self) -> Result<PathBuf> {
        configured(
            self.module.as_ref(),
            "HEW_LIVE_NODE_MODULE",
            &[
                sdk_bin()?.join("../lib/hew/live-node"),
                sdk_bin()?.join("live-node"),
            ],
        )
    }
    fn runtime(&self) -> Result<PathBuf> {
        let (installed, cargo) = if cfg!(target_os = "windows") {
            ("hew.dll", "hew_native.dll")
        } else if cfg!(target_os = "macos") {
            ("libhew.dylib", "libhew_native.dylib")
        } else {
            ("libhew.so", "libhew_native.so")
        };
        let bin = sdk_bin()?;
        configured(
            self.runtime.as_ref(),
            "HEW_LIVE_RUNTIME",
            &[bin.join(cargo), bin.join("../lib/hew").join(installed)],
        )
    }
}

fn sdk_bin() -> Result<PathBuf> {
    Ok(std::env::current_exe()?
        .parent()
        .ok_or("companion has no directory")?
        .to_owned())
}
fn executable(name: &str) -> String {
    if cfg!(windows) {
        format!("{name}.exe")
    } else {
        name.to_owned()
    }
}
fn configured(
    explicit: Option<&PathBuf>,
    variable: &str,
    candidates: &[PathBuf],
) -> Result<PathBuf> {
    if let Some(path) = explicit
        .cloned()
        .or_else(|| std::env::var_os(variable).map(PathBuf::from))
    {
        return Ok(path);
    }
    candidates
        .iter()
        .find(|path| path.exists())
        .cloned()
        .ok_or_else(|| {
            format!("SDK artefact missing; set {variable} or its command-line option").into()
        })
}

#[derive(Args, Clone)]
struct BuildTools {
    #[arg(long)]
    compiler: Option<PathBuf>,
    #[arg(long)]
    wasi_sdk: Option<PathBuf>,
    #[arg(long)]
    wasm_lib_dir: Option<PathBuf>,
}

impl BuildTools {
    fn toolchain(&self) -> Result<build::Toolchain> {
        Ok(build::Toolchain {
            compiler: configured(
                self.compiler.as_ref(),
                "HEW_LIVE_COMPILER",
                &[sdk_bin()?.join(executable("hew"))],
            )?,
            wasi_sdk: configured(
                self.wasi_sdk.as_ref(),
                "HEW_WASI_SDK",
                &[sdk_bin()?.join("../lib/hew/wasi-sdk")],
            )?,
            wasm_lib_dir: configured(
                self.wasm_lib_dir.as_ref(),
                "HEW_LIVE_WASM_LIB_DIR",
                &[
                    sdk_bin()?.join("../lib/wasm32-wasip1"),
                    sdk_bin()?.join("../wasm32-wasip1/debug"),
                ],
            )?,
        })
    }
}

#[derive(Subcommand)]
enum Operation {
    /// Prepare the ordinary Hew transport module against one native runtime.
    PrepareTransport {
        #[arg(long)]
        compiler: PathBuf,
        #[arg(long)]
        runtime: PathBuf,
        #[arg(long)]
        output: PathBuf,
    },
    /// Build ordinary Hew source with generated portable service bindings.
    Build {
        #[arg(long)]
        source: PathBuf,
        #[arg(long)]
        output: PathBuf,
        #[command(flatten)]
        tools: BuildTools,
    },
    /// Export a checked job contract for an independently built component.
    Describe {
        #[arg(long)]
        component: PathBuf,
        #[arg(long)]
        operation: String,
        #[arg(long)]
        revision: std::num::NonZeroI64,
    },
    /// Host portable components behind an authenticated typed node grant.
    Serve {
        #[command(flatten)]
        native: Native,
        #[arg(long)]
        cache: PathBuf,
        /// Authenticate this administrator for deployment and delivery.
        #[arg(
            long,
            required_unless_present = "allow_jobs",
            conflicts_with = "allow_jobs"
        )]
        allow_peer: Option<String>,
        /// Offer only isolated portable jobs to this authenticated node.
        #[arg(long)]
        allow_jobs: Option<String>,
        /// Prefix destinations provided by this reference node's service grant.
        #[arg(long, default_value = "")]
        destination_prefix: String,
    },
    /// Attach an editor using local JSON lines and the typed remote node service.
    Attach {
        #[command(flatten)]
        native: Native,
        /// Deployment node URI, for example `quic://host:9000`.
        #[arg(long)]
        endpoint: String,
        #[arg(long)]
        node: String,
        #[command(flatten)]
        tools: BuildTools,
    },
}

#[derive(Deserialize)]
struct Request {
    id: Value,
    #[serde(flatten)]
    operation: RequestOperation,
}

#[derive(Deserialize)]
#[serde(tag = "op", rename_all = "snake_case")]
enum RequestOperation {
    Prepare {
        component: PathBuf,
    },
    BuildPrepare {
        source: PathBuf,
    },
    Context {
        source: PathBuf,
    },
    Replace {
        digest: String,
        predecessor: u64,
        within_ms: u64,
    },
    Status,
    Preview {
        digest: String,
        preview: host::Preview,
        within_ms: u64,
    },
    RouteAt {
        epoch: u64,
        digest: String,
        source: String,
        body: String,
    },
    Route {
        source: String,
        body: String,
    },
}

struct Services {
    destination_prefix: String,
}
impl host::Services for Services {
    fn destination(&self, source: String) -> host::ServiceCall<Option<String>> {
        let destination = format!("{}{source}", self.destination_prefix);
        Box::pin(async move { Ok(Some(destination)) })
    }
    fn emit(&self, message: host::Delivery) -> host::ServiceCall<()> {
        Box::pin(async move {
            eprintln!(
                "{}",
                json!({"event":"delivery", "destination":message.destination, "body":message.body})
            );
            Ok(())
        })
    }
}

fn status(value: host::Status) -> Value {
    json!({"epoch":value.epoch, "digest":network::format_digest(value.digest)})
}

async fn request(
    client: &network::Client,
    operation: RequestOperation,
    tools: &BuildTools,
) -> Result<Value> {
    match operation {
        RequestOperation::Context { source } => {
            let compiler = configured(
                tools.compiler.as_ref(),
                "HEW_LIVE_COMPILER",
                &[sdk_bin()?.join(executable("hew"))],
            )?
            .canonicalize()?;
            Ok(json!({"version":1, "compiler":compiler, "sources":build::source_context(&source)?}))
        }
        RequestOperation::Prepare { component } => {
            Ok(json!({"digest":client.prepare(component).await?}))
        }
        RequestOperation::BuildPrepare { source } => {
            let toolchain = tools.toolchain()?;
            let bytes =
                tokio::task::spawn_blocking(move || build::build(&source, &toolchain)).await??;
            let file = tempfile::Builder::new().suffix(".wasm").tempfile()?;
            std::fs::write(file.path(), bytes)?;
            Ok(json!({"digest":client.prepare(file.path().to_owned()).await?}))
        }
        RequestOperation::Replace {
            digest,
            predecessor,
            within_ms,
        } => {
            let receipt = client.replace(digest, predecessor, within_ms).await?;
            Ok(
                json!({"epoch":receipt.status.epoch, "digest":network::format_digest(receipt.status.digest), "accepted":receipt.accepted}),
            )
        }
        RequestOperation::Preview {
            digest,
            preview,
            within_ms,
        } => Ok(serde_json::to_value(
            client.preview(digest, preview, within_ms).await?,
        )?),
        RequestOperation::Status => Ok(status(client.status().await?)),
        RequestOperation::RouteAt {
            epoch,
            digest,
            source,
            body,
        } => {
            let expected = host::Status {
                epoch,
                digest: network::parse_digest(&digest)?,
            };
            let accepted = client
                .route_at(expected, host::Event { source, body })
                .await?;
            Ok(json!({"accepted": accepted}))
        }
        RequestOperation::Route { source, body } => {
            Ok(json!({"accepted":client.route(host::Event { source, body }).await?}))
        }
    }
}

fn describe(component: &Path, operation: &str, revision: std::num::NonZeroI64) -> Result<Value> {
    if revision.get() < 1
        || !operation.contains('.')
        || !operation.split('.').all(|part| {
            part.starts_with(|c: char| c == '_' || c.is_ascii_alphabetic())
                && part.bytes().all(|b| b == b'_' || b.is_ascii_alphanumeric())
        })
    {
        return Err("expected a qualified operation and a positive revision".into());
    }
    let host = host::Host::jobs()?;
    let mut bytes = Vec::new();
    std::fs::File::open(component)?
        .take((host.policy().max_component_bytes as u64).saturating_add(1))
        .read_to_end(&mut bytes)?;
    let module = host.prepare_job(&bytes)?;
    Ok(json!({
        "operation": operation,
        "revision": revision.get(),
        "digest": network::format_digest(module.digest()),
        "size": bytes.len(),
        "profile": host.job_profile(),
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    match Options::parse().command {
        Operation::PrepareTransport {
            compiler,
            runtime,
            output,
        } => {
            let (identity, target) = network::local_identity(&compiler)?;
            let module = network::prepare(&output, &compiler, &runtime, &identity, &target)?;
            std::fs::write(
                output.join("network.json"),
                serde_json::to_vec_pretty(&module.manifest)?,
            )?;
            println!("{}", module.path.display());
        }
        Operation::Build {
            source,
            output,
            tools,
        } => {
            std::fs::write(output, build::build(&source, &tools.toolchain()?)?)?;
        }
        Operation::Describe {
            component,
            operation,
            revision,
        } => {
            let contract = describe(&component, &operation, revision)?;
            println!("{}", serde_json::to_string_pretty(&contract)?);
        }
        Operation::Serve {
            native,
            cache,
            allow_peer,
            allow_jobs,
            destination_prefix,
        } => {
            // SAFETY: explicitly selected local SDK artefacts are trusted native code.
            let server = unsafe {
                network::Server::open(
                    native.runtime()?,
                    network::Module::read(&native.module()?)?,
                    ArtifactCache::open(cache)?,
                    Arc::new(Services { destination_prefix }),
                )
                .await?
            };
            if let Some(peer) = allow_peer {
                eprintln!("node started; waiting for authorized peer {peer}");
                server.grant(peer).await?;
            } else if let Some(peer) = allow_jobs {
                eprintln!("node started; waiting for authorized job submitter {peer}");
                server.grant_processor(peer).await?;
            } else {
                return Err("missing peer identity".into());
            }
            eprintln!("authorized peer watcher active");
            // EOF is an orderly service shutdown, convenient for parent process ownership.
            tokio::task::spawn_blocking(|| {
                for line in std::io::stdin().lock().lines() {
                    if line.is_err() {
                        break;
                    }
                }
            })
            .await?;
            server.close().await?;
        }
        Operation::Attach {
            native,
            endpoint,
            node,
            tools,
        } => {
            // SAFETY: explicitly selected local SDK artefacts are trusted native code.
            let client = unsafe {
                network::Client::connect(
                    native.runtime()?,
                    network::Module::read(&native.module()?)?,
                    endpoint,
                    node,
                )
                .await?
            };
            attach(client, &tools).await?;
        }
    }
    Ok(())
}

/// Serve local editor JSON lines until standard input closes.
async fn attach(client: network::Client, tools: &BuildTools) -> Result<()> {
    let (send, mut receive) = tokio::sync::mpsc::channel(8);
    std::thread::spawn(move || {
        for line in std::io::stdin().lock().lines() {
            if send.blocking_send(line).is_err() {
                break;
            }
        }
    });
    let mut input_failure = None;
    while let Some(line) = receive.recv().await {
        let reply = match line {
            Ok(line) => respond(&client, &line, tools).await,
            // The rejected line has been consumed; later requests remain
            // correctly framed.
            Err(error) if error.kind() == std::io::ErrorKind::InvalidData => {
                failure(&Value::Null, &format!("invalid request: {error}"))
            }
            Err(error) => {
                input_failure = Some(error);
                break;
            }
        };
        println!("{reply}");
        std::io::stdout().flush()?;
    }
    client.close().await?;
    input_failure.map_or(Ok(()), |error| Err(error.into()))
}

fn failure(id: &Value, error: &str) -> Value {
    json!({"id":id,"ok":false,"error":error})
}

/// Answer one editor line. A malformed or unknown request is a protocol
/// failure for that request only, never the end of the attached session.
async fn respond(client: &network::Client, line: &str, tools: &BuildTools) -> Value {
    let value: Value = match serde_json::from_str(line) {
        Ok(value) => value,
        Err(error) => return failure(&Value::Null, &format!("invalid request: {error}")),
    };
    // Correlate the failure whenever the editor supplied an identity.
    let id = value.get("id").cloned().unwrap_or(Value::Null);
    let parsed: Request = match serde_json::from_value(value) {
        Ok(parsed) => parsed,
        Err(error) => return failure(&id, &format!("invalid request: {error}")),
    };
    match request(client, parsed.operation, tools).await {
        Ok(result) => json!({"id":parsed.id,"ok":true,"result":result}),
        Err(error) => failure(&parsed.id, &error.to_string()),
    }
}
