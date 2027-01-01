//! Name the shared runtime after the exact Hew release.
//!
//! The runtime ABI is not stable across releases, so a program linked against
//! the shared runtime records the release in the name it loads: the ELF
//! `SONAME` `libhew.so.<version>` or the Mach-O install name
//! `@rpath/libhew.<version>.dylib`. Releases install side by side, and a
//! program never loads a runtime it was not built against.
//!
//! Cargo writes the library as `libhew_native.so` / `libhew_native.dylib`, so the
//! script also links the versioned name to it beside Cargo's output. A program
//! or test linked against the in-tree runtime then resolves the name it records
//! exactly as it does against an installed one.

use std::path::Path;

/// The runtime's C-defined thread-locals that generated code reads: the stack
/// limit (`hew_cabi::STACK_LIMIT_SYMBOL`) and the poll state
/// (`hew_cabi::POLL_SYMBOL`).
const THREAD_SLOTS: [&str; 2] = ["hew_stack_limit", "hew_poll"];

fn main() {
    let version = std::env::var("CARGO_PKG_VERSION").expect("Cargo supplies the package version");
    let target_os = std::env::var("CARGO_CFG_TARGET_OS").expect("Cargo supplies the target OS");
    let out = std::path::PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    // Cargo's OUT_DIR is <profile>/build/<package>/out.
    let profile = out.ancestors().nth(3).expect("Cargo profile directory");
    match target_os.as_str() {
        "linux" | "freebsd" => {
            let soname = format!("libhew.so.{version}");
            println!("cargo:rustc-link-arg-cdylib=-Wl,-soname,{soname}");
            // Rust exports only its own items, but generated code also reads
            // the runtime's C-defined thread-locals. LLD and mold
            // merge this anonymous version script with rustc's; GNU ld refuses
            // a second anonymous script, so Linux links with Rust's own LLD.
            if target_os == "linux" {
                use_rust_lld();
            }
            let script = out.join("exports.map");
            let globals: String = THREAD_SLOTS
                .iter()
                .map(|slot| format!(" {slot};"))
                .collect();
            std::fs::write(&script, format!("{{\n  global:{globals}\n}};\n"))
                .expect("write the runtime's extra export list");
            for slot in THREAD_SLOTS {
                println!("cargo:rustc-link-arg-cdylib=-Wl,-u,{slot}");
            }
            println!(
                "cargo:rustc-link-arg-cdylib=-Wl,--version-script={}",
                script.display()
            );
            link_versioned_name(profile, "libhew_native.so", &soname);
        }
        "macos" => {
            let name = format!("libhew.{version}.dylib");
            println!("cargo:rustc-link-arg-cdylib=-Wl,-install_name,@rpath/{name}");
            // Export the runtime's C-defined thread-locals beside rustc's list.
            for slot in THREAD_SLOTS {
                println!("cargo:rustc-link-arg-cdylib=-Wl,-u,_{slot}");
                println!("cargo:rustc-link-arg-cdylib=-Wl,-exported_symbol,_{slot}");
            }
            // Mach-O records numeric versions only; a pre-release keeps its
            // release number (0.12.0-rc1 -> 0.12.0). Each release is its own
            // install name, so the compatibility version is the release itself.
            let numeric = version.split(['-', '+']).next().unwrap_or(&version);
            println!("cargo:rustc-link-arg-cdylib=-Wl,-current_version,{numeric}");
            println!("cargo:rustc-link-arg-cdylib=-Wl,-compatibility_version,{numeric}");
            link_versioned_name(profile, "libhew_native.dylib", &name);
        }
        // The `hew eval` prompt's lines import the runtime from this library.
        // One DLL cannot import another's thread-locals, so they reach the
        // stack limit through its C-defined accessor
        // (`hew_cabi::STACK_LIMIT_ACCESSOR`).
        "windows" if std::env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc") => {
            println!("cargo:rustc-link-arg-cdylib=/EXPORT:hew_stack_limit_slot");
        }
        _ => {}
    }
}

/// Link with the LLD that ships with the Rust toolchain, as rustc itself does
/// on x86-64 Linux, so the version scripts merge whatever the system linker
/// is. A toolchain without it keeps the system linker.
fn use_rust_lld() {
    let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| "rustc".into());
    let host = std::env::var("HOST").expect("Cargo supplies the host triple");
    let Some(sysroot) = std::process::Command::new(rustc)
        .args(["--print", "sysroot"])
        .output()
        .ok()
        .filter(|output| output.status.success())
        .and_then(|output| String::from_utf8(output.stdout).ok())
    else {
        return;
    };
    let gcc_ld = Path::new(sysroot.trim())
        .join("lib/rustlib")
        .join(host)
        .join("bin/gcc-ld");
    if gcc_ld.join("ld.lld").is_file() {
        println!("cargo:rustc-link-arg-cdylib=-B{}", gcc_ld.display());
        println!("cargo:rustc-link-arg-cdylib=-fuse-ld=lld");
    } else {
        println!(
            "cargo:warning=no Rust LLD at {}; GNU ld cannot export the runtime's stack limit",
            gcc_ld.display()
        );
    }
}

/// Point `<profile>/<versioned>` at Cargo's `<profile>/<cargo_name>`, which
/// the link after this script produces. A relative link survives moving the
/// target directory.
#[cfg_attr(
    not(unix),
    allow(
        unused_variables,
        reason = "only Unix hosts link ELF and Mach-O runtimes"
    )
)]
fn link_versioned_name(profile: &Path, cargo_name: &str, versioned: &str) {
    #[cfg(unix)]
    {
        let link = profile.join(versioned);
        if std::fs::read_link(&link).is_ok_and(|current| current == Path::new(cargo_name)) {
            return;
        }
        let _ = std::fs::remove_file(&link);
        if let Err(error) = std::os::unix::fs::symlink(cargo_name, &link) {
            println!(
                "cargo:warning=cannot link {} to {cargo_name}: {error}",
                link.display()
            );
        }
    }
}
