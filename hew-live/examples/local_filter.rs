//! A local application pairs its own trusted filter with the portable
//! implementation built from the same source. Only the latter crosses QUIC.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_live::component::{cache::ArtifactCache, host, network};
use hew_live::native;
use sha2::{Digest as _, Sha256};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

struct NoDelivery;

impl host::Services for NoDelivery {
    fn destination(&self, _: String) -> host::ServiceCall<Option<String>> {
        panic!("a processor must never use production routing")
    }

    fn emit(&self, _: host::Delivery) -> host::ServiceCall<()> {
        panic!("a processor must never publish a delivery")
    }
}

async fn install(
    server: &network::Server,
    module: &network::Module,
    digest: [u8; 32],
) -> Result<()> {
    // SAFETY: the operator built this stateless filter from local_filter.hew
    // with the matching transport toolchain. It requires only baseline CPU
    // features. All paths belong to this private, immutable build.
    unsafe { server.install_native_filter(digest, module.clone()).await? };
    for index in 0..4 {
        let mut invalid = module.clone();
        let manifest = &mut invalid.manifest;
        let field = match index {
            0 => &mut manifest.compiler,
            1 => &mut manifest.target,
            2 => &mut manifest.runtime_sha256,
            _ => &mut manifest.module_sha256,
        };
        field.push('x');
        // SAFETY: same trusted file. Only the expected identity differs.
        assert!(unsafe { server.install_native_filter(digest, invalid).await }.is_err());
    }
    Ok(())
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let caller = std::env::args()
        .nth(1)
        .ok_or("expected the submitting node ID")?;
    let runtime = PathBuf::from(std::env::var("HEW_LIVE_RUNTIME")?);
    let transport = network::Module::read(Path::new(&std::env::var("HEW_LIVE_NODE_MODULE")?))?;
    let digest = Sha256::digest(std::fs::read("local.wasm")?).into();
    let path = PathBuf::from(format!("local.{}", std::env::consts::DLL_EXTENSION));
    let manifest = native::prepare(
        Path::new("local.o"),
        &runtime,
        &path,
        &transport.manifest.compiler,
        &transport.manifest.target,
    )?;
    let module = network::Module {
        path: path.canonicalize()?,
        manifest,
    };
    // SAFETY: this private launcher uses the same local compiler and runtime
    // for the transport and filter. No network input selects either module.
    let server = unsafe {
        network::Server::open(
            runtime,
            transport.clone(),
            ArtifactCache::open("local-cache")?,
            Arc::new(NoDelivery),
        )
        .await?
    };
    server.grant_processor(caller).await?;
    println!("processor started");
    // Keep the component executor runnable between local commands.
    loop {
        let line = tokio::task::spawn_blocking(|| -> std::io::Result<String> {
            let mut line = String::new();
            std::io::stdin().read_line(&mut line)?;
            Ok(line)
        })
        .await??;
        if line.is_empty() {
            break;
        }
        match line.trim() {
            "install" => {
                install(&server, &module, digest).await?;
                // SAFETY: the local transport is trusted and has no filter
                // symbol. The loader must reject it before changing dispatch.
                let missing = unsafe {
                    server
                        .install_native_filter(digest, transport.clone())
                        .await
                };
                assert!(missing.is_err(), "accepted a module with no filter export");
                println!("installed {}", module.manifest.module_sha256);
            }
            "retire" => {
                server.retire_native_filter().await?;
                println!("retired");
            }
            _ => return Err("unknown local operation".into()),
        }
    }
    server.close().await
}
