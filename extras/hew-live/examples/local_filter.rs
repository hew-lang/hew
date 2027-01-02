//! A local application pairs its own trusted filter with the portable
//! implementation built from the same source. Only the latter crosses QUIC.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_live::component::{build, cache::ArtifactCache, host, network};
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

// Only the operator builds a pair. The module, adapters and normalization
// source all come from this application. A file beside the running server
// cannot change either input. Retain the private directory until shutdown.
fn prepare(directory: &Path, runtime: &Path) -> Result<([u8; 32], network::Module)> {
    let compiler =
        PathBuf::from(std::env::var_os("HEW_LIVE_COMPILER").ok_or("expected HEW_LIVE_COMPILER")?);
    for (name, source) in [
        ("function.hew", include_str!("labels/function.hew")),
        ("local_filter.hew", include_str!("labels/local_filter.hew")),
        (
            "function_router.hew",
            include_str!("labels/function_router.hew"),
        ),
    ] {
        std::fs::write(directory.join(name), source)?;
    }
    let module = network::prepare_filter(
        &directory.join("local_filter.hew"),
        &compiler,
        runtime,
        &directory.join(format!("filter.{}", std::env::consts::DLL_EXTENSION)),
    )?;
    let portable = build::build(
        &directory.join("function_router.hew"),
        &build::Toolchain {
            compiler,
            wasi_sdk: std::env::var("HEW_WASI_SDK")?.into(),
            wasm_lib_dir: std::env::var("HEW_LIVE_WASM_LIB_DIR")?.into(),
        },
    )?;
    // Publish only the portable half to the caller in the launcher's
    // empty workspace. Its digest is taken directly from the build.
    let digest = Sha256::digest(&portable).into();
    std::fs::File::create_new("local.wasm")?.write_all(&portable)?;
    Ok((digest, module))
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
        match index {
            // A matching version label alone must not authorize installation.
            0 => manifest.compiler = manifest.compiler.lines().next().unwrap().to_owned(),
            1 => manifest.target.push('x'),
            2 => manifest.runtime_sha256.push('x'),
            _ => manifest.module_sha256.push('x'),
        }
        // SAFETY: same trusted file. Only the expected identity differs.
        assert!(unsafe { server.install_native_filter(digest, invalid).await }.is_err());
    }
    Ok(())
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let callers = std::env::args().skip(1);
    if callers.len() == 0 {
        return Err("expected a submitting node ID".into());
    }
    let runtime = PathBuf::from(std::env::var("HEW_LIVE_RUNTIME")?);
    let transport = network::Module::read(Path::new(&std::env::var("HEW_LIVE_NODE_MODULE")?))?;
    let directory = tempfile::tempdir()?;
    let (digest, module) = prepare(directory.path(), &runtime)?;
    // SAFETY: this private launcher uses the same local compiler and runtime
    // for the transport and filter. No network input selects either module.
    let server = unsafe {
        network::Server::open_with_policy(
            runtime,
            transport.clone(),
            ArtifactCache::open("local-cache")?,
            Arc::new(NoDelivery),
            host::HostPolicy {
                max_payload_bytes: 1024,
                ..host::HostPolicy::default()
            },
        )
        .await?
    };
    for caller in callers {
        server.grant_processor(caller).await?;
    }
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
