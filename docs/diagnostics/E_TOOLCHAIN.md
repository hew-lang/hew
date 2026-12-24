# E_TOOLCHAIN

A tool or file that `hew` needs is missing from this machine.

Building needs a C compiler to link with and the Hew runtime library.
Debugging needs `lldb` or `gdb`, and running WASI programs needs `wasmtime`.
One of them was not found or did not start.

## How to fix

Run `hew doctor`: it checks each tool and says how to get the missing ones.
