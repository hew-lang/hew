# hew-embed

The Hew compiler as a library that runs inside a phone app. A project's source
goes in, and a WebAssembly module for `hew_runtime.wasm` comes out. The app
runs the module in the system web view with `@hew-lang/wasm-host`. Nothing
needs a network, and with the `lld` feature nothing starts another process,
which iOS does not allow.

`include/hew_embed.h` is the C interface; Kotlin reaches it through JNI and
Swift directly. In Rust, use `Compiler`:

```rust,no_run
let runtime = std::fs::read("hew_runtime.wasm").unwrap();
let compiler = hew_embed::Compiler::new(&runtime, &std::env::temp_dir()).unwrap();
let project = r#"{"entry": "main.hew", "files": [
    {"path": "main.hew", "source": "fn main() { println(\"hello\"); }"}
]}"#;
let compiled = compiler.compile(project).unwrap();
assert!(compiled.module.is_some());
```

The module runs only on the runtime it was linked against, so an app ships
both from one Hew release.

## Building

On a development machine the crate needs nothing extra. It runs `wasm-ld` from
`PATH`, as `hew build` does:

```sh
cargo run -p hew-embed --example compile -- \
    target/wasm32-wasip1/debug/hew_runtime.wasm main.hew main.wasm
```

An app build needs LLVM and LLD built for the phone, with only the WebAssembly
backend. `scripts/build-mobile-compiler.sh` builds both, then this crate:

```sh
scripts/build-mobile-compiler.sh android arm64-v8a
scripts/build-mobile-compiler.sh ios arm64
```
