### Changed (breaking)

- **`std.net.quic.new_client()` verifies server certificates by default.**
  Client endpoints created with `quic.new_client()` now verify server
  certificates against the bundled Mozilla root store instead of skipping TLS
  verification. Use `quic.new_client_with_ca(ca_pem)` for self-signed or
  private CA servers.
- **`std.net.broadcast_except` and `hew_tcp_broadcast_except` removed.**
  Removed the process-global TCP broadcast helper that wrote synchronously to
  every open TCP socket across actors.

### Security

- **`std.net.quic.new_client()` default TLS verification.** Removed the
  permissive `NoVerifier` default from `quic.new_client()` so QUIC clients
  verify server certificates and handshake signatures by default.
- **`hew_dist_inject_swim_gossip` gated behind `HEW_DIST_TEST_PROBE=1`.**
  The distributed test probe now fails closed (`-1`) unless explicitly armed
  by the test harness, matching the other mutating distributed probes.
- **`std.work` lane ownership check on job settlement.** `Backlog.finish`
  now requires the caller's lane identifier to match the job's current holder,
  preventing another lane from settling a job it does not hold.
- **`std.crypto.password` host Argon2 work ceiling and blocking-pool offload.**
  `WorkLimit::Host` now rejects extreme Argon2 parameters (`m_cost > 1 GiB`,
  `t_cost > 100`, `p_cost > 16`) before allocating, and `hew_password_*`
  operations offload onto the blocking pool.
- **`std.net.ipnet` SSRF-safe classification.** `is_private()` now covers
  IPv4 link-local (`169.254.0.0/16`), IPv6 unique local (`fc00::/7`), and IPv6
  link-local (`fe80::/10`), and both `is_private()` and `is_loopback()` unwrap
  IPv4-mapped IPv6 addresses (`::ffff:0:0/96`).
- **`std.text.template` recursion depth limit.** Added a maximum nesting depth
  (`64`) for `{{if}}` and `{{range}}` blocks, returning
  `TemplateError.MaxDepthExceeded` instead of overflowing the stack.
- **`std.log` field-key sanitization and narrowing bounds checks.** `log.field*`
  builders sanitize whitespace, `=`, quotes, and control characters in keys,
  and `set_level`/`set_format` clamp `i64` values before narrowing to `i32`.
- **`hew live` reload control peer verification.** `hew_reload_start` now
  verifies control socket ownership/permissions and kernel peer credentials
  (`SO_PEERCRED` / `getpeereid`) before accepting `dlopen` patch paths.

### Fixed

- **`std.net.quic` non-blocking endpoint close.** `hew_quic_endpoint_close`
  initiates QUIC endpoint closure and releases resources without blocking on
  `wait_idle().await`.
- **`std.text.template` `Ctx.set_*` overwrite bug.** Setting an existing
  scalar or list key on `Ctx` now replaces the previous value instead of
  leaving the first value shadowed in place.
- **`std.crypto.encrypt` allocation-error reporting and open-error clearing.**
  `hew_encrypt_try_seal_base64_hew` and `hew_encrypt_try_open_hew` now use
  fallible managed-string allocation so `CryptoError.AllocationFailure` is
  reachable, and `hew_encrypt_last_open_error_code` clears the slot on read.
- **`std.net.mime` case-insensitive extensions and path-separator handling.**
  `mime.from_ext` now normalizes case, and `mime.from_path` stops extension
  scanning at `/` and `\`.
- **QUIC mesh runtime teardown.** `quic_mesh_destroy` drops remaining runtime
  `Arc` handles instead of leaking them with `std::mem::forget`.
