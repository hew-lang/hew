//! Typed deployment control over ordinary authenticated Hew node services.

use std::path::{Path, PathBuf};
use std::process::Command;

use wit_bindgen_core::wit_parser::Resolve;

use crate::native::Manifest;

mod control;
mod native;

/// A committed deployment observation.
#[derive(Debug)]
pub struct Receipt {
    pub status: super::host::Status,
    pub accepted: u64,
}

pub use super::cache::format_digest;

/// Read a component identity as exactly 32 hexadecimal bytes.
///
/// # Errors
/// Returns an error for any other spelling or length.
pub fn parse_digest(value: &str) -> Result<[u8; 32]> {
    // `from_str_radix` alone accepts a leading `+`, so check every digit.
    if value.len() != 64 || !value.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        return Err("component identity must contain 64 hexadecimal digits".into());
    }
    let mut digest = [0; 32];
    for (index, byte) in digest.iter_mut().enumerate() {
        *byte = u8::from_str_radix(&value[index * 2..index * 2 + 2], 16)?;
    }
    Ok(digest)
}

/// An authenticated native node hosting an isolated portable deployment.
pub struct Server {
    control: std::sync::Arc<control::Control>,
}

impl std::fmt::Debug for Server {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.debug_struct("Server").finish_non_exhaustive()
    }
}

#[derive(Clone, Copy)]
enum Service {
    Control,
    Processor,
}

impl Server {
    /// Start the node described by the ordinary `HEW_NODE_CONFIG` configuration.
    ///
    /// # Safety
    /// Runtime and module files must be trusted, immutable native code.
    /// # Errors
    /// Returns native startup, identity or component engine errors.
    pub async unsafe fn open(
        runtime: PathBuf,
        module: Module,
        cache: super::cache::ArtifactCache,
        services: std::sync::Arc<dyn super::host::Services>,
    ) -> Result<Self> {
        // SAFETY: caller establishes trusted immutable files.
        unsafe {
            Self::open_with_policy(
                runtime,
                module,
                cache,
                services,
                super::host::HostPolicy::default(),
            )
            .await
        }
    }

    /// Start a node with explicit finite portable execution bounds.
    /// # Safety
    /// Runtime and module files must be trusted, immutable native code.
    /// # Errors
    /// Returns policy, native startup or component engine errors.
    pub async unsafe fn open_with_policy(
        runtime: PathBuf,
        module: Module,
        cache: super::cache::ArtifactCache,
        services: std::sync::Arc<dyn super::host::Services>,
        policy: super::host::HostPolicy,
    ) -> Result<Self> {
        use std::sync::{Arc, Mutex};
        let host = super::host::Host::with_policy(services, policy)?;
        // SAFETY: caller establishes trusted immutable files.
        let worker = unsafe { native::Worker::open(runtime, module).await? };
        let observer = worker.execute(|driver| Ok(driver.observer())).await?;
        let control = Arc::new(control::Control {
            host: Arc::new(host.with_observer(observer)),
            cache: Arc::new(cache),
            worker: worker.clone(),
            handle: tokio::runtime::Handle::current(),
            lifecycle: Mutex::new(control::Lifecycle::default()),
            drained: tokio::sync::Notify::new(),
            deployment: tokio::sync::RwLock::new(None),
            prepared: Arc::new(control::Preparations::default()),
        });
        let context = Arc::clone(&control);
        if let Err(error) = worker
            .execute(move |driver| control::install(driver, context))
            .await
        {
            let _ = worker.execute(native::Driver::close).await;
            return Err(error);
        }
        Ok(Self { control })
    }

    /// Grant the typed control service to one exact authenticated node identity.
    /// # Errors
    /// Returns native peer or export errors.
    pub async fn grant(&self, identity: String) -> Result<()> {
        self.control
            .worker
            .execute(move |driver| driver.grant(&identity, Service::Control))
            .await
    }

    /// Grant isolated jobs to one authenticated node. The peer can supply
    /// components to this cache, but cannot activate, route or inspect a
    /// deployment. Use a dedicated cache per trust domain.
    /// # Errors
    /// Returns native peer or export errors.
    pub async fn grant_processor(&self, identity: String) -> Result<()> {
        self.control
            .worker
            .execute(move |driver| driver.grant(&identity, Service::Processor))
            .await
    }

    /// Pair an approved local text filter with the exact portable component
    /// it implements. A different digest always takes the portable path.
    /// Only the embedding application can install or retire native code.
    ///
    /// # Safety
    /// The application must authorize this immutable same-build module for
    /// all job submitters, including its CPU requirements and provenance.
    /// A `filter_event_v1` export, if present, must implement the generated Hew C ABI
    /// for `fn(source: string, body: string) -> string`. An empty result
    /// filters the event. The function must be bounded, stateless, free of
    /// external effects and equivalent to the named component. Native code
    /// is trusted process code and does not run under guest fuel limits.
    /// Never accept a native path, manifest or pairing from a remote job.
    ///
    /// # Errors
    /// Failed preparation keeps the old choice. A failure collecting
    /// unreachable code after activation reports that the switch occurred.
    pub async unsafe fn install_native_filter(
        &self,
        portable: [u8; 32],
        module: Module,
    ) -> Result<()> {
        self.control
            .worker
            .execute(move |driver| {
                // SAFETY: the embedding application supplies the approved local code.
                unsafe { driver.install_filter(portable, &module) }
            })
            .await
    }

    /// Complete preceding native calls and restore portable-only execution.
    /// # Errors
    /// Returns native worker or generation collection failures.
    pub async fn retire_native_filter(&self) -> Result<()> {
        self.control
            .worker
            .execute(native::Driver::retire_filter)
            .await
    }

    /// Revoke grants and drain native and portable resources.
    /// # Errors
    /// Returns cleanup failures.
    pub async fn close(self) -> Result<()> {
        self.control.close().await
    }
}

impl Drop for Server {
    fn drop(&mut self) {
        let control = std::sync::Arc::clone(&self.control);
        control.handle.clone().spawn(async move {
            let _ = control.close().await;
        });
    }
}

/// A client holding the ordinary typed control actor grant.
pub struct Client {
    worker: native::Worker,
}

impl std::fmt::Debug for Client {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.debug_struct("Client").finish_non_exhaustive()
    }
}

impl Client {
    /// Connect through the native node's configured credentials and peer grant.
    /// # Safety
    /// Runtime and module files must be trusted, immutable native code.
    /// # Errors
    /// Returns native startup, authentication or service-grant errors.
    pub async unsafe fn connect(
        runtime: PathBuf,
        module: Module,
        endpoint: String,
        identity: String,
    ) -> Result<Self> {
        // SAFETY: caller establishes trusted immutable files.
        let worker = unsafe { native::Worker::open(runtime, module).await? };
        worker
            .execute(move |driver| driver.connect(&endpoint, &identity))
            .await?;
        Ok(Self { worker })
    }

    /// Upload and validate immutable component bytes without changing activation.
    /// # Errors
    /// Returns file, transport or validation failures.
    pub async fn prepare(&self, path: PathBuf) -> Result<String> {
        let path = path
            .to_str()
            .ok_or("component path is not UTF-8")?
            .to_owned();
        self.worker
            .execute(move |driver| driver.prepare(&path))
            .await
    }

    /// Replace the expected predecessor within the requested fence duration.
    /// # Errors
    /// Returns transport, preparation or replacement failures.
    pub async fn replace(
        &self,
        digest: String,
        predecessor: u64,
        within_ms: u64,
    ) -> Result<Receipt> {
        self.worker
            .execute(move |driver| driver.replace(&digest, predecessor, within_ms))
            .await
    }

    /// Observe the current authoritative epoch and digest.
    /// # Errors
    /// Returns transport or service failures.
    pub async fn status(&self) -> Result<super::host::Status> {
        self.worker.execute(native::Driver::status).await
    }

    /// Route one event through the retained active instance.
    /// # Errors
    /// Returns transport or guest failures.
    pub async fn route(&self, event: super::host::Event) -> Result<bool> {
        self.worker
            .execute(move |driver| driver.route(&event.source, &event.body))
            .await
    }

    /// Route only at the observed active epoch and digest. `None` means the
    /// peer refused a stale job before calling the guest. `Some(false)` is
    /// the guest's own decision. A transport failure has no such guarantee.
    ///
    /// # Errors
    /// Returns transport or guest failures.
    pub async fn route_at(
        &self,
        expected: super::host::Status,
        event: super::host::Event,
    ) -> Result<Option<bool>> {
        self.worker
            .execute(move |driver| driver.route_at(expected, &event.source, &event.body))
            .await
    }

    /// Execute an isolated candidate using explicit simulated service results.
    /// The active deployment and production services are not used.
    /// # Errors
    /// Returns transport, input, preview execution or deadline failures.
    pub async fn preview(
        &self,
        digest: String,
        preview: super::host::Preview,
        within_ms: u64,
    ) -> Result<super::host::PreviewOutcome> {
        self.worker
            .execute(move |driver| driver.preview(&digest, &preview, within_ms))
            .await
    }

    /// Release the client grant and shut down its native node.
    /// # Errors
    /// Returns native cleanup failures.
    pub async fn close(self) -> Result<()> {
        self.worker.execute(native::Driver::close).await
    }
}

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

/// Prepared native code importing the host's one native runtime.
#[derive(Clone, Debug)]
pub struct Module {
    pub path: PathBuf,
    pub manifest: Manifest,
}

impl Module {
    /// Read a prepared local transport manifest without loading native code.
    ///
    /// # Errors
    /// Returns file or decoding errors for the manifest.
    pub fn read(directory: &Path) -> Result<Self> {
        let manifest = serde_json::from_slice(&std::fs::read(directory.join("network.json"))?)?;
        Ok(Self {
            path: directory.join(if cfg!(target_os = "macos") {
                "network.dylib"
            } else {
                "network.so"
            }),
            manifest,
        })
    }
}

/// Generate the ordinary Hew node service and its SDK callback adapter.
/// Event records come from the same WIT declarations as component bindings.
///
/// # Errors
/// Returns contract-generation or filesystem errors.
pub fn write_sources(directory: &Path) -> Result<()> {
    let mut resolve = Resolve::default();
    let package = resolve.push_str("router.wit", super::ROUTER_WIT)?;
    let world = resolve.select_world(&[package], Some("router"))?;
    let records = super::hew_bindings::wire_records(&resolve, world)?;
    super::write_host_headers(directory)?;
    std::fs::write(directory.join("node.hew"), include_str!("network/node.hew"))?;
    std::fs::write(directory.join("network_records.hew"), records)?;
    std::fs::write(directory.join("bridge.c"), include_str!("network/bridge.c"))?;
    Ok(())
}

/// Match the compiler build and baseline platform used by a trusted
/// local transport or filter. A version alone can name several binaries.
///
/// # Errors
/// Returns an error if the compiler cannot identify its build.
pub fn local_identity(compiler: &Path) -> Result<(String, String)> {
    let output = Command::new(compiler)
        .args(["version", "--verbose"])
        .output()?;
    if !output.status.success() {
        return Err("could not read compiler identity".into());
    }
    let version = std::str::from_utf8(&output.stdout)?.trim();
    let identity = match version.lines().nth(1) {
        Some(id) if id.starts_with("build-id ") || id.starts_with("UUID ") => version.to_owned(),
        // Some linkers omit the debug identity. For an explicit executable
        // path we can still match the bytes of the compiler itself.
        _ if compiler.components().count() == 1 => {
            return Err("pass the compiler path to identify this build".into());
        }
        _ => {
            let digest = super::cache::digest(&std::fs::read(compiler)?);
            format!("{version}\nsha256:{}", format_digest(digest))
        }
    };
    let target = format!("{}-{}", std::env::consts::ARCH, std::env::consts::OS);
    Ok((identity, target))
}

/// Compile a trusted local `apply(source: string, body: string) -> string`
/// filter. Check its generated declarations before linking. The operator
/// still owns approval of the source and its portable equivalent.
///
/// # Errors
/// Returns toolchain, declaration, linker or filesystem errors.
pub fn prepare_filter(
    source: &Path,
    compiler: &Path,
    runtime: &Path,
    output: &Path,
) -> Result<Module> {
    let (identity, target) = local_identity(compiler)?;
    let work = tempfile::tempdir()?;
    let dir = work.path();
    let object = dir.join("filter.o");
    let symbol = native::FILTER_EXPORT;
    run(Command::new(compiler)
        .args(["build", "--emit-obj", "--export-c"])
        .arg(format!("apply={symbol}"))
        .arg(source)
        .arg("-o")
        .arg(&object))?;
    // Dynamic loading checks only the name. Ask the C compiler to compare
    // the actual export with the signature the driver calls through Apply.
    super::write_host_headers(dir)?;
    let check = dir.join("check.c");
    std::fs::write(
        &check,
        format!(
            r#"#include "filter.h"
typedef int32_t (*Apply)(const HewText *, const HewText *, HewText **, HewError **);
_Static_assert(_Generic(&{symbol}, Apply: 1, default: 0),
    "expected apply(source: string, body: string) -> string");
"#
        ),
    )?;
    run(Command::new("cc")
        .args(["-std=c11", "-fsyntax-only"])
        .arg(check))?;
    let manifest = crate::native::prepare(&object, runtime, output, &identity, &target)?;
    Ok(Module {
        path: output.canonicalize()?,
        manifest,
    })
}

/// Compile the transport module without executing its code or granting access.
/// Uses the same native generation linker and runtime identity checks as other
/// embedded Hew code. The caller retains the immutable output directory.
///
/// # Errors
/// Returns source, toolchain, generation-linker or filesystem errors.
pub fn prepare(
    directory: &Path,
    compiler: &Path,
    runtime: &Path,
    compiler_identity: &str,
    target: &str,
) -> Result<Module> {
    write_sources(directory)?;
    let mut compile = Command::new(compiler);
    compile.args(["build", "--emit-obj"]);
    for name in [
        "start",
        "status_epoch",
        "status_digest",
        "receipt_epoch",
        "receipt_digest",
        "receipt_accepted",
    ] {
        compile.args(["--export-c", &format!("{name}=network_{name}")]);
    }
    for name in [
        "grant",
        "grant_processor",
        "revoke",
        "close_server",
        "connect",
        "close_client",
        "client_prepare",
        "client_replace",
        "client_status",
        "client_route",
        "client_route_at",
        "client_preview",
    ] {
        compile.args(["--export-c", &format!("{name}=network_{name}")]);
    }
    run(compile
        .arg(directory.join("node.hew"))
        .arg("-o")
        .arg(directory.join("node.o")))?;
    run(Command::new("cc")
        .args(["-std=c11", "-fPIC", "-Wall", "-Wextra", "-Werror", "-c"])
        .arg("-I")
        .arg(directory)
        .arg(directory.join("bridge.c"))
        .arg("-o")
        .arg(directory.join("bridge.o")))?;
    run(Command::new("ld")
        .arg("-r")
        .arg(directory.join("node.o"))
        .arg(directory.join("bridge.o"))
        .arg("-o")
        .arg(directory.join("network.o")))?;
    let path = directory.join(if cfg!(target_os = "macos") {
        "network.dylib"
    } else {
        "network.so"
    });
    let manifest = crate::native::prepare(
        &directory.join("network.o"),
        runtime,
        &path,
        compiler_identity,
        target,
    )?;
    Ok(Module { path, manifest })
}

fn run(command: &mut Command) -> Result<()> {
    let output = command.output()?;
    if !output.status.success() {
        return Err(format!("{command:?}: {}", String::from_utf8_lossy(&output.stderr)).into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{format_digest, parse_digest};

    #[test]
    fn component_identity_requires_exactly_64_hexadecimal_digits() {
        let digest: [u8; 32] =
            std::array::from_fn(|index| u8::try_from(index * 7).expect("small index") ^ 0xa5);
        let canonical = format_digest(digest);
        assert_eq!(parse_digest(&canonical).unwrap(), digest);
        assert_eq!(
            parse_digest(&canonical.to_ascii_uppercase()).unwrap(),
            digest
        );
        // Signed radix syntax is not a hexadecimal digit, even though
        // `u8::from_str_radix("+f", 16)` accepts it.
        for invalid in [
            "+f".repeat(32),
            "0".repeat(63),
            "0".repeat(65),
            format!("{}g", "0".repeat(63)),
            format!("{}é", "0".repeat(62)),
        ] {
            assert!(parse_digest(&invalid).is_err(), "{invalid:?}");
        }
    }
}
