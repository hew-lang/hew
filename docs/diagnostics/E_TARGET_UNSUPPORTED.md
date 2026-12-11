# E_TARGET_UNSUPPORTED

The program uses a feature that the selected target does not provide.

Some standard-library modules depend on the operating system. WebAssembly
targets such as `wasm32-wasip1` have no processes, raw sockets or native
threads, so code that uses them cannot run there. Features that work in a
reduced form on the target are reported as warnings; features that cannot
work at all are errors. The message names the feature and why.

## Example

Checked with `hew check --target wasm32-wasip1`:

```hew,ignore
import std.process;

fn main() {
    let output = process.run("ls", []);
}
```

## How to fix

Build for a native target, or keep the target-specific code out of the
WebAssembly build and use a capability the target provides.
