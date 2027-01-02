# hew-wasm

WebAssembly bindings for Hew source analysis, built with `wasm-bindgen`.

The package checks source and answers editor requests. To compile and run
programs in a page as well, use
[`@hew-lang/browser-compiler`](../hew-browser-compiler/README.md), which has the
same editor functions.

It powers browser-based tooling such as:

- Online playground with real-time diagnostics
- In-browser syntax highlighting
- Client-side type checking
- AST, formatter, symbol, hover, and inlay-hint support for editor integrations

## Browser API surface

The package exports JSON-string APIs for the current developer-tooling surface:

- `parse_source(source)` returns `{ ast, diagnostics }`.
- `type_check(source)` returns `{ diagnostics, type_info }`, where `type_info`
  contains byte-span keyed, user-facing resolved types for hover/editor UI.
- `format_source(source)` returns `{ formatted, diagnostics }`; `formatted` is
  `null` when fatal parser diagnostics are present.
- `analyze(source)` returns `{ diagnostics, tokens, symbols, type_info }`.
- Editor helpers include `hover`, `complete`, `document_symbols`,
  `semantic_tokens`, `folding_ranges`, `signature_help`, `inlay_hints`,
  `goto_definition`, `find_references`, `prepare_rename`, `rename`,
  `code_actions`, and `get_keywords`.

Diagnostics include stable `phase`, `kind`, nested `span`, `message`, `notes`,
and `suggestions` fields, plus `source_hash` and producer-owned `fixes` (title,
applicability and byte-range edits). Pass diagnostics unchanged to `code_actions`;
human suggestions are prose. Stale snapshots and imported origins do not produce
root-buffer edits. The legacy `start_offset` / `end_offset` fields remain
for existing browser bridges.

## Imported files

`analyze`, `type_check` and `semantic_tokens` accept an optional
`Map<string, string | Uint8Array>` of files that the source can import or
include. A diagnostic in an imported file names it in `source_module` and
counts UTF-8 bytes from its start. The standard library is built in, and a
missing file is an error, never a read of the host.

`isize` and `usize` are 32 bits, as they are in every WebAssembly program.

## Build and validation

From the repository root:

```sh
make npm-packages      # stage the npm packages and test them
make playground-check  # build this package and test its JavaScript exports
```

The staged package is `target/npm/@hew-lang/wasm`: `wasm.js` with its
`wasm_bg.wasm`. Set `HEW_NPM_STAGE_ROOT` to stage somewhere else.

For WASI execution (`hew build --target=wasm32-wasi`), consult the separate
[WASM capability matrix](../../docs/wasm-capability-matrix.md).

## Part of the Hew compiler

This crate is an internal component of the [Hew](https://github.com/hew-lang/hew) compiler toolchain.
