### Source changes

#### Rust compiler hosts

- `hew_parser::module::Module::items` and
  `hew_types::stdlib_loader::ModuleInfo::source_items` now hold an
  `Arc<Vec<Spanned<Item>>>`. Convert a vector with `.into()`, iterate with
  `.iter()` and use `Arc::make_mut` before editing a module.
- Read `TypeCheckOutput::selected_builtin_items` directly in place of
  `selected_builtin_program.items`. Hosts constructing a checker output can
  initialize `embedded_prelude` with `Default::default()`.
- Retain an `Arc<hew_compile::CheckedStd>` per `StdKey` with
  `FrontendOptions::use_std`. The checker’s `DependencyAnalysisCache`,
  `FinalizationReuse` and the batch reuse counters have been removed.
- The `fn_sigs`, `type_defs`, `source_function_targets`, `resolved_expr_types`,
  `resolved_annotation_types` and `resolved_binding_types` fields of
  `TypeCheckOutput` use `hew_types::LayeredMap`. Hosts can convert
  a `HashMap` with `.into()`. Initialize `library_lowering` with
  `Default::default()` for an output without shared functions.
- `HirItem::Function` holds an `Arc<HirFn>`. Use `.into()` to wrap
  a function and `Arc::make_mut` before changing a shared function. Initialize
  `HirModule::function_proofs` with `Default::default()` when building HIR by hand.

### Behaviour changes

#### Compiler inspection tools

Library paths reserve module and file numbers before program files.
Function bodies have reserved ranges of binding and HIR node numbers. Each
library file has its own range of declaration numbers. Only imported modules
appear in the tables, so the numbers can have gaps. Tools that compare dumps
should match declarations by their owner and source occurrence. Rust hosts
should use `TypeCheckOutput::file_span_indices`, `DefTable::modules()` and
`DefTable::ids()`. Use `DefTable::contains` to check whether a row exists.

For filesystem libraries, `StdKey` identifies the inventory of paths, editor
buffers and target settings. A change to the contents of an existing disk
file can leave the key unchanged. Reuse the `CheckedStd` for that key across
requests. Each request selects the current revision of each file it reads.
