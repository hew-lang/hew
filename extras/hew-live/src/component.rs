//! Typed component contracts for independently owned portable router instances.

use std::path::Path;

use wit_bindgen_core::{wit_parser::Resolve, Files};

#[cfg(feature = "component")]
pub mod build;
#[cfg(feature = "component")]
pub mod cache;
mod hew_bindings;
#[cfg(feature = "component")]
pub mod host;
#[cfg(feature = "component")]
pub mod network;
#[cfg(feature = "component")]
pub mod telemetry;

/// The portable reference service's source contract, shared by guest bindings.
pub const ROUTER_WIT: &str = include_str!("../wit/router.wit");

#[derive(Clone, Copy)]
enum GuestContract {
    Router,
    Telemetry,
}

impl GuestContract {
    fn world(self) -> &'static str {
        match self {
            Self::Router => "router",
            Self::Telemetry => "telemetry",
        }
    }

    fn wit(self) -> &'static str {
        match self {
            Self::Router => ROUTER_WIT,
            Self::Telemetry => include_str!("../wit/telemetry/telemetry.wit"),
        }
    }

    fn adapter_header(self) -> &'static [u8] {
        match self {
            Self::Router => include_bytes!("component/router_contract.h"),
            Self::Telemetry => include_bytes!("component/telemetry_contract.h"),
        }
    }
}

/// Host bindings retain component async calls instead of blocking the guest.
#[cfg(feature = "component")]
pub mod bindings {
    wasmtime::component::bindgen!({
        path: "wit",
        world: "router",
        additional_derives: [serde::Serialize, serde::Deserialize],
        imports: { default: async | store | trappable },
        exports: { default: async | store },
    });
}

/// Return the ordinary Hew service module generated from the canonical WIT.
/// Editors and portable builds consume this same source, without a disk module.
///
/// # Errors
/// Returns WIT parsing or unsupported service-type diagnostics.
pub fn service_module_source() -> Result<String, Box<dyn std::error::Error + Send + Sync>> {
    service_module_for(GuestContract::Router)
}

fn service_module_for(
    contract: GuestContract,
) -> Result<String, Box<dyn std::error::Error + Send + Sync>> {
    let mut resolve = Resolve::default();
    let package = resolve.push_str("guest.wit", contract.wit())?;
    let world = resolve.select_world(&[package], Some(contract.world()))?;
    Ok(hew_bindings::generate(&resolve, world)?.0)
}

fn network_records() -> Result<String, Box<dyn std::error::Error + Send + Sync>> {
    let mut resolve = Resolve::default();
    let package = resolve.push_str("router.wit", ROUTER_WIT)?;
    let world = resolve.select_world(&[package], Some("router"))?;
    hew_bindings::wire_records(&resolve, world)
}

/// Write the Hew modules used to check guest and transport sources without
/// building a component or loading a runtime.
///
/// # Errors
/// Returns WIT, source generation or filesystem diagnostics.
pub fn write_hew_sources(directory: &Path) -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    std::fs::create_dir_all(directory)?;
    for contract in [GuestContract::Router, GuestContract::Telemetry] {
        let path = directory.join(format!("{}_services.hew", contract.world()));
        std::fs::write(path, service_module_for(contract)?)?;
    }
    std::fs::write(directory.join("network_records.hew"), network_records()?)?;
    Ok(())
}

/// Generate canonical C bindings, ordinary Hew service functions and the SDK
/// lifecycle adapter, including async callbacks and subtasks.
///
/// # Errors
/// Returns WIT parsing, unsupported service-type, generation or filesystem errors.
pub fn write_guest_bindings(
    directory: &Path,
) -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    write_guest_bindings_for(directory, GuestContract::Router)
}

fn write_guest_bindings_for(
    directory: &Path,
    contract: GuestContract,
) -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    let mut resolve = Resolve::default();
    let package = resolve.push_str("guest.wit", contract.wit())?;
    let world = resolve.select_world(&[package], Some(contract.world()))?;
    let mut files = Files::default();
    wit_bindgen_c::Opts::default()
        .build()
        .generate(&mut resolve, world, &mut files)?;
    let (hew, services) = hew_bindings::generate(&resolve, world)?;
    files.push(
        &format!("{}_services.hew", contract.world()),
        hew.as_bytes(),
    );
    let adapter = include_str!("component/guest_adapter.c")
        .replace("/* HEW_WIT_SERVICE_BINDINGS */", &services);
    files.push(
        &format!("{}_adapter.c", contract.world()),
        adapter.as_bytes(),
    );
    files.push("guest_contract.h", contract.adapter_header());
    write_host_headers(directory)?;
    for (name, contents) in files.iter() {
        std::fs::write(directory.join(name), contents)?;
    }
    Ok(())
}

// Embed the canonical same-build SDK declarations so installed companions do
// not depend on the source checkout used to build them.
fn write_host_headers(directory: &Path) -> Result<(), std::io::Error> {
    std::fs::create_dir_all(directory)?;
    std::fs::write(
        directory.join("hew.h"),
        include_bytes!("../../../runtime/hew-cabi/include/hew.h"),
    )?;
    std::fs::write(
        directory.join("hew_host.h"),
        include_bytes!("../../../runtime/hew-cabi/include/hew_host.h"),
    )
}

#[cfg(test)]
mod source_tests {
    use super::{write_guest_bindings_for, write_hew_sources, GuestContract};

    #[test]
    fn source_checks_use_the_same_modules_as_portable_guests() {
        let checked = tempfile::tempdir().unwrap();
        write_hew_sources(checked.path()).unwrap();
        for contract in [GuestContract::Router, GuestContract::Telemetry] {
            let built = tempfile::tempdir().unwrap();
            write_guest_bindings_for(built.path(), contract).unwrap();
            let name = format!("{}_services.hew", contract.world());
            assert_eq!(
                std::fs::read_to_string(checked.path().join(&name)).unwrap(),
                std::fs::read_to_string(built.path().join(&name)).unwrap(),
                "{name}"
            );
        }
    }
}
