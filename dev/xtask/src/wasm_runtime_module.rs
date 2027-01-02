//! Link the WASI runtime and standard library into the shared runtime module
//! that side modules (`hew build --target wasm32-wasi --link=dynamic`) import
//! from, so a page or app downloads the runtime once and each program as a few
//! kilobytes.

use std::collections::BTreeSet;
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

    let mut symbols = BTreeSet::new();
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
    let body_end = 60usize.checked_add(size).ok_or("truncated symbol index")?;
    let body = rest.get(60..body_end).ok_or("truncated symbol index")?;
    let raw_count = body
        .get(..width)
        .ok_or("truncated symbol index")?
        .iter()
        .fold(0u64, |n, byte| (n << 8) | u64::from(*byte));
    let count = usize::try_from(raw_count).map_err(|_| "truncated symbol index")?;
    let table_bytes = count.checked_mul(width).ok_or("truncated symbol index")?;
    let names_offset = width
        .checked_add(table_bytes)
        .ok_or("truncated symbol index")?;
    let mut rest_names = body.get(names_offset..).ok_or("truncated symbol index")?;
    let mut out = Vec::with_capacity(count.min(rest_names.len()));
    for _ in 0..count {
        let Some(end) = rest_names.iter().position(|&byte| byte == 0) else {
            return Err("truncated symbol index".into());
        };
        let symbol = std::str::from_utf8(&rest_names[..end])
            .map_err(|_| "symbol name is not UTF-8")?
            .to_owned();
        out.push(symbol);
        rest_names = &rest_names[end + 1..];
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::archive_symbols;

    fn make_archive(member_name: &str, body: &[u8]) -> Vec<u8> {
        let mut archive = b"!<arch>\n".to_vec();
        archive.extend_from_slice(
            format!("{member_name:<16}{:<32}{:<10}`\n", "", body.len()).as_bytes(),
        );
        archive.extend_from_slice(body);
        archive
    }

    #[test]
    fn reads_the_gnu_symbol_index() {
        let mut index = vec![0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0];
        index.extend_from_slice(b"hew_a\0memcpy\0");
        let archive = make_archive("/", &index);
        assert_eq!(archive_symbols(&archive).unwrap(), ["hew_a", "memcpy"]);
    }

    #[test]
    fn reads_the_sym64_symbol_index() {
        let mut index = Vec::new();
        index.extend_from_slice(&1u64.to_be_bytes());
        index.extend_from_slice(&0u64.to_be_bytes());
        index.extend_from_slice(b"__powidf2\0");
        let archive = make_archive("/SYM64/", &index);
        assert_eq!(archive_symbols(&archive).unwrap(), ["__powidf2"]);
    }

    #[test]
    fn an_archive_without_an_index_is_refused() {
        let archive = make_archive("a.o/", b"");
        assert!(archive_symbols(&archive).is_err());
    }

    #[test]
    fn overflowing_symbol_counts_are_refused() {
        let gnu = make_archive("/", &u32::MAX.to_be_bytes());
        assert!(archive_symbols(&gnu).is_err());
        let sym64 = make_archive("/SYM64/", &u64::MAX.to_be_bytes());
        assert!(archive_symbols(&sym64).is_err());
    }

    #[test]
    fn truncated_symbol_name_lists_are_refused() {
        // Declares 2 symbols, provides only 1 NUL-terminated name.
        let mut short = vec![0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0];
        short.extend_from_slice(b"hew_a\0");
        assert!(archive_symbols(&make_archive("/", &short)).is_err());

        // Declares 2 symbols, second name lacks its trailing NUL byte.
        let mut unterminated = vec![0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0];
        unterminated.extend_from_slice(b"hew_a\0memcpy");
        assert!(archive_symbols(&make_archive("/", &unterminated)).is_err());
    }
}
