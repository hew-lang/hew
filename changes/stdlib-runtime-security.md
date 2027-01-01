### Changed (breaking)

- **`std.net.broadcast_except` and `hew_tcp_broadcast_except` removed.**
  Removed the process-global TCP broadcast helper that wrote synchronously to
  every open TCP socket across actors.

### Security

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
- **`std.net.ipnet` address classification.** `is_private()` covers every range
  that the public internet doesn't route, and both `is_private()` and
  `is_loopback()` look at the IPv4 address inside an IPv6 address.
- **`std.text.template` recursion depth limit.** Added a maximum nesting depth
  (`64`) for `{{if}}` and `{{range}}` blocks, returning
  `TemplateError.MaxDepthExceeded` instead of overflowing the stack.
- **`std.log` keeps messages, keys and values apart.** `log.field` replaces
  whitespace, `=`, quotes and control characters in keys, a message can no
  longer add fields, and each entry stays on one line.
- **`hew live` reload control peer verification.** `hew_reload_start` now
  verifies control socket ownership/permissions and kernel peer credentials
  (`SO_PEERCRED` / `getpeereid`) before accepting `dlopen` patch paths.

### Fixed

- **`std.net.quic` non-blocking endpoint close.** `hew_quic_endpoint_close`
  initiates QUIC endpoint closure and releases resources without blocking on
  `wait_idle().await`.
- **`std.text.template` `Ctx.set` / `Ctx.set_list` overwrite bug.** Setting an
  existing scalar or list key on `Ctx` now replaces the previous value instead
  of leaving the first value shadowed in place.
- **`std.crypto.encrypt` allocation-error reporting and open-error clearing.**
  `hew_encrypt_try_seal_base64_hew` and `hew_encrypt_try_open_hew` now use
  fallible managed-string allocation so `CryptoError.AllocationFailure` is
  reachable, and `hew_encrypt_last_open_error_code` clears the slot on read.
- **`std.net.mime` case-insensitive extensions and path-separator handling.**
  `mime.from_ext` now normalizes case, and `mime.from_path` stops extension
  scanning at `/` and `\`.
- **QUIC mesh runtime teardown.** `quic_mesh_destroy` drops remaining runtime
  `Arc` handles instead of leaking them with `std::mem::forget`.
