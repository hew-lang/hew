### Security

- Reject non-loopback `Host` headers and cross-origin `Origin` headers on the profiler HTTP server (`HEW_PPROF`) with `403 Forbidden`, and enforce a concurrent connection cap (`64`) and 5-second header read timeout.
- Refuse symlinks (`symlink_metadata`) and create profiler discovery directories atomically with `0o700` permissions in both `hew-runtime` and `hew-observe`.
- Validate `hew.generate` workspace root containment and reject flag-shaped CLI arguments in `hew-lsp` `execute_command`.

### Fixed

- Reject empty gzip input (`&[]`) as `CorruptInput` in `gzip_decompress` instead of silently returning empty bytes.
- Replace recursive TOML, YAML, and JSON tree walks and value drops in `hew-codec` and `hew-std` with iterative traversals and a TOML stringify depth guard.
- Return null fail-closed from `hew_ser_finish_raw` when payload buffer allocation fails.
