# E_RESERVED_NATIVE_SYMBOL

Native code in a package defines a symbol with the runtime's reserved prefix.

Symbols that start with `hew_` belong to the Hew runtime. A package symbol with
that prefix could clash with the runtime when linking.

## How to fix

Rename the symbol, both in the native code and in the `extern "C"` block, as
the message suggests.
