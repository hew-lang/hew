# hew-capability-gen

Typed generator for the repository-root
`wasm-capability-manifest.toml` authority.

The manifest defines which operations need a native host. Name the exact
function or method when a module or type also provides portable operations.
Use a receiver declaration for an opaque host handle. Import aliases refer
to the same declaration.

The generator produces the following files and tables.

- `compiler/hew-types/src/wasm_capabilities_generated.rs` supplies the checker
  with capability identifiers and rejection rules.
- `examples/playground/wasm-capabilities.json` supplies WASI exclusions
  to `scripts/gen-playground-manifest.py`.
- `docs/wasm-capability-matrix.md` shows the feature policy and the
  runnable cases in `examples/playground/manifest.json`.

Use these targets to regenerate and verify the checked-in files.

```sh
make wasm-capability
make wasm-capability-check
```

`make wasm-capability-check` compares every generated file byte for byte.

Use `[[playground_wasi]]` for an example that requires an unavailable host
operation. For each runnable example, `tools/hew-cli/tests/wasi_run_e2e.rs` compiles
and executes it under WASI and compares the output.
