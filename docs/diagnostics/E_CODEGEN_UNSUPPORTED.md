# E_CODEGEN_UNSUPPORTED

The program uses a feature that this target does not support yet.

The program is valid, but the selected target cannot compile one of its
features. The message names the feature.

## How to fix

Build for a target that supports the feature, usually the native target, or
avoid it on this target. The
[WebAssembly capability matrix](https://github.com/hew-lang/hew/blob/main/docs/wasm-capability-matrix.md)
lists what each WebAssembly target supports.
