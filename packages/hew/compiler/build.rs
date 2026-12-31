//! Embeds the runtime module that compiled programs link against. The compiler
//! writes its build ID into every program, so both must come from one build.
use std::{env, fs, path::PathBuf};

fn main() {
    println!("cargo:rerun-if-env-changed=HEW_WASM_RUNTIME");
    let root = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap()).join("../../..");
    let runtime = env::var_os("HEW_WASM_RUNTIME").map_or_else(
        || root.join("target/wasm32-wasip1/release/hew_runtime.wasm"),
        PathBuf::from,
    );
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
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    fs::write(out.join("hew_runtime.wasm"), bytes).unwrap();
}
