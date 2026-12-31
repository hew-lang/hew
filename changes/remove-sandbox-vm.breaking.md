### Native, ABI and wire changes

**`@hew-lang/sandbox-vm` is no longer published.** Compile programs in the page
with `@hew-lang/browser-compiler` and run them with `@hew-lang/wasm-host`; the
[browser compiler's README](../hew-browser-compiler/README.md) has a complete
worker. `@hew-lang/wasm` no longer exports `compileToSandboxBytecode`,
`compileProjectToSandboxBytecode` or the functions that the VM called, and its
analysis functions are unchanged.

**The editor package checks 32-bit `isize` and `usize`.** They were 64 bits in
`@hew-lang/wasm` and are 32 bits in every WebAssembly program. Use `i64` or
`u64` for values that need 64 bits.
