### Source changes

#### Rust compiler hosts

- `hew_parser::module::Module::items` and
  `hew_types::stdlib_loader::ModuleInfo::source_items` now hold an
  `Arc<Vec<Spanned<Item>>>`. Convert a vector with `.into()`, iterate with
  `.iter()` and use `Arc::make_mut` before editing a module.
- Read `TypeCheckOutput::selected_builtin_items` directly in place of
  `selected_builtin_program.items`. Hosts constructing a checker output can
  initialize `embedded_prelude` with `Default::default()`.
