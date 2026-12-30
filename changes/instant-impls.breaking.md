### Native, ABI and wire changes

- Rust crates that match every variant handle `hew_types::ResolvedTy::Instant`.
  An `instant` used to resolve to `ResolvedTy::I64`.
