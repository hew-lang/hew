//! Link the WASI runtime and standard library into the shared runtime module
//! that side modules (`hew build --target wasm32-wasi --link=dynamic`) import
//! from, so a page or app downloads the runtime once and each program as a few
//! kilobytes.

use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use hew_cabi::wasm_side::{
    with_custom_section, C_EXPORTS, LOADER_EXPORTS, RUNTIME_MODULE, RUNTIME_SECTION,
};
use sha2::{Digest, Sha256};

use crate::Result;

const ARCHIVES: [&str; 2] = ["libhew_std.a", "libhew_runtime.a"];
const LIBC: &str = "libwasi_libc.a";

pub(crate) fn run(args: &[String]) -> Result<()> {
    let [flag, lib_dir] = args else {
        return Err(format!(
            "usage: xtask wasm-runtime-module --lib-dir DIR\n\nwrites DIR/{RUNTIME_MODULE}"
        ));
    };
    if flag != "--lib-dir" {
        return Err(format!("unknown option {flag}"));
    }
    let lib_dir = Path::new(lib_dir);
    let archives: Vec<PathBuf> = ARCHIVES.iter().map(|name| lib_dir.join(name)).collect();
    let libc = lib_dir.join(LIBC);
    let missing: Vec<String> = archives
        .iter()
        .chain(std::iter::once(&libc))
        .filter(|path| !path.is_file())
        .map(|path| path.display().to_string())
        .collect();
    if !missing.is_empty() {
        return Err(format!("missing WASI archives: {}", missing.join(", ")));
    }

    let mut symbols = std::collections::BTreeSet::new();
    for archive in &archives {
        let bytes = fs::read(archive).map_err(|e| format!("read {}: {e}", archive.display()))?;
        let names = archive_symbols(&bytes).map_err(|e| format!("{}: {e}", archive.display()))?;
        symbols.extend(names.into_iter().filter(|name| name.starts_with("hew_")));
    }

    let scratch = tempfile::tempdir().map_err(|e| format!("create scratch directory: {e}"))?;
    let response = scratch.path().join("exports.rsp");
    let mut lines = String::new();
    for name in symbols.iter().map(String::as_str).chain(LOADER_EXPORTS) {
        writeln!(lines, "--export={name}").expect("write to string");
    }
    for name in C_EXPORTS {
        writeln!(lines, "--export-if-defined={name}").expect("write to string");
    }
    fs::write(&response, lines).map_err(|e| format!("write {}: {e}", response.display()))?;
    let unstamped = scratch.path().join(RUNTIME_MODULE);

    let (linker, flavour) = rust_lld()?;
    let status = Command::new(&linker)
        .args(flavour)
        .args([
            "--no-entry",
            "--export-table",
            "--growable-table",
            "--strip-all",
        ])
        .args(hew_cabi::WASM_SHADOW_STACK_LINK_ARGS)
        .arg(format!("@{}", response.display()))
        .args(&archives)
        .arg(&libc)
        .arg("-o")
        .arg(&unstamped)
        .status()
        .map_err(|e| format!("run {}: {e}", linker.display()))?;
    if !status.success() {
        return Err(format!("linking {RUNTIME_MODULE} failed ({status})"));
    }

    let module = fs::read(&unstamped).map_err(|e| format!("read {}: {e}", unstamped.display()))?;
    let digest = Sha256::digest(&module);
    let mut short = String::new();
    for byte in &digest[..16] {
        write!(short, "{byte:02x}").expect("write to string");
    }
    let identity = format!("hew-runtime {} {short}", env!("CARGO_PKG_VERSION"));
    let output = lib_dir.join(RUNTIME_MODULE);
    fs::write(
        &output,
        with_custom_section(module, RUNTIME_SECTION, identity.as_bytes()),
    )
    .map_err(|e| format!("write {}: {e}", output.display()))?;
    println!(
        "{}: {} hew exports, {identity}",
        output.display(),
        symbols.len()
    );
    Ok(())
}

/// The linker rustc itself uses for wasm32, so the module is linked by the
/// LLVM that produced the archives and needs no separate LLVM install.
fn rust_lld() -> Result<(PathBuf, [&'static str; 2])> {
    let rustc = |arg: &str| -> Result<String> {
        let output = Command::new("rustc")
            .args(["--print", arg])
            .output()
            .map_err(|e| format!("run rustc: {e}"))?;
        if !output.status.success() {
            return Err(format!("rustc --print {arg} failed"));
        }
        Ok(String::from_utf8_lossy(&output.stdout).trim().to_owned())
    };
    let linker = Path::new(&rustc("sysroot")?)
        .join("lib/rustlib")
        .join(rustc("host-tuple")?)
        .join("bin")
        .join(format!("rust-lld{}", std::env::consts::EXE_SUFFIX));
    if !linker.is_file() {
        return Err(format!(
            "{} is missing; install the Rust toolchain's lld",
            linker.display()
        ));
    }
    Ok((linker, ["-flavor", "wasm"]))
}

/// Defined external symbols, from an ar archive's own symbol index.
fn archive_symbols(bytes: &[u8]) -> Result<Vec<String>> {
    let rest = bytes
        .strip_prefix(b"!<arch>\n")
        .ok_or("not an ar archive")?;
    let header = rest.get(..60).ok_or("truncated archive header")?;
    let name = std::str::from_utf8(&header[..16])
        .map_err(|_| "bad member name")?
        .trim();
    let size: usize = std::str::from_utf8(&header[48..58])
        .map_err(|_| "bad member size")?
        .trim()
        .parse()
        .map_err(|_| "bad member size")?;
    let width = match name {
        "/" => 4,
        "/SYM64/" => 8,
        _ => return Err("archive has no symbol index".into()),
    };
    let body = rest.get(60..60 + size).ok_or("truncated symbol index")?;
    let count = body
        .get(..width)
        .ok_or("truncated symbol index")?
        .iter()
        .fold(0usize, |n, byte| n << 8 | usize::from(*byte));
    let names = body
        .get(width + count * width..)
        .ok_or("truncated symbol index")?;
    names
        .split(|byte| *byte == 0)
        .take(count)
        .map(|name| String::from_utf8(name.to_vec()).map_err(|_| "symbol name is not UTF-8".into()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::archive_symbols;

    #[test]
    fn reads_the_gnu_symbol_index() {
        let names = b"hew_a\0memcpy\0";
        let mut index = vec![0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0];
        index.extend_from_slice(names);
        let mut archive = b"!<arch>\n".to_vec();
        archive
            .extend_from_slice(format!("{:<16}{:<32}{:<10}`\n", "/", "", index.len()).as_bytes());
        archive.extend_from_slice(&index);
        assert_eq!(archive_symbols(&archive).unwrap(), ["hew_a", "memcpy"]);
    }

    #[test]
    fn an_archive_without_an_index_is_refused() {
        let mut archive = b"!<arch>\n".to_vec();
        archive.extend_from_slice(format!("{:<16}{:<32}{:<10}`\n", "a.o/", "", 0).as_bytes());
        assert!(archive_symbols(&archive).is_err());
    }
}
