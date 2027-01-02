//! Collects the files a browser needs. The compiler writes the build ID of
//! `hew_runtime.wasm` into every program, so both must come from one build.
use std::{env, fs, path::PathBuf};

fn main() {
    println!("cargo:rerun-if-env-changed=HEW_WASM_RUNTIME");
    let package = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    // `xtask compiler-package` puts all of them in `web/`. A checkout has them
    // where they are written and built.
    let published = package.join("web");
    let (host, built) = if published.is_dir() {
        (published.clone(), published)
    } else {
        let root = package.join("../../..");
        (
            root.join("web/hew-wasm-host/src"),
            root.join("target/wasm32-wasip1/release"),
        )
    };
    for name in ["index.js", "wasi.js", "stack.js", "worker.js"] {
        let file = host.join(name);
        println!("cargo:rerun-if-changed={}", file.display());
        fs::copy(&file, out.join(name)).unwrap_or_else(|e| panic!("{}: {e}", file.display()));
    }

    let runtime = env::var_os("HEW_WASM_RUNTIME")
        .map_or_else(|| built.join("hew_runtime.wasm"), PathBuf::from);
    println!("cargo:rerun-if-changed={}", runtime.display());
    // A lint or a build of the whole workspace has no runtime. A program built
    // like that gets `CompileError.Unavailable`.
    let bytes = fs::read(&runtime).unwrap_or_else(|error| {
        println!(
            "cargo:warning=hew.compiler cannot compile: {}: {error}; run `make wasm-runtime-release` or set HEW_WASM_RUNTIME",
            runtime.display()
        );
        Vec::new()
    });
    fs::write(out.join("hew_runtime.wasm"), bytes).unwrap();
}
