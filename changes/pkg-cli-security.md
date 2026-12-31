### Changed (breaking)

- `hew pkg install` now refuses packages missing a publisher signature or registry counter-signature by default. Pass `--allow-unsigned` to install unsigned packages.

### Security

- Bound package signing key verification in `hew-pkg` to `key_type == "ed25519"`, matching `fingerprint`, and the SHA-256 fingerprint computed from the decoded public key bytes.
- Verified registry signing key `algorithm == "ed25519"` and computed SHA-256 key fingerprints instead of trusting server-returned `key_id` alone.
- Switched Ed25519 signature verification to reject weak public keys and use strict verification (`verify_strict`).
- Bounded archive decompression reads inside `hew-pkg`'s `unpacked_tree_checksum` to `MAX_UNPACKED_TARBALL_BYTES` to prevent unbounded memory growth on compressed archives.
- Validated package names in `hew-pkg` index path lookup helpers (`checked_index_path`, `checked_deprecation_path`) to prevent path traversal.
- Added a 300-second total HTTP request timeout on registry clients and refused non-HTTPS download URLs for HTTPS registries (allowing loopback `http://127.0.0.1`, `http://localhost`, and `http://[::1]`).
- Hardened signing key and credentials file loading against symlink following (`O_NOFOLLOW`), enforced restrictive permissions on secret signing keys on Unix, and zeroized sensitive key/token buffers in memory.
- Rejected response-file and dangerous driver/linker flags (`@file`, `-B`, `-specs=`, `-Wl,`, `-Xlinker`, `-fplugin=`, `-wrapper`, `-plugin`, `-Xclang`, `-load`, `-o`, `-o<path>`) in `[native]` `cflags`, `cxxflags`, and `asflags` while keeping `-O*` optimization flags allowed.
- Rejected backslashes, ASCII control characters, Windows reserved device names, trailing dots/spaces, and case-folded path collisions in `hew-pkg` tarball normalization and extraction, and switched extraction file creation to `create_new(true)`.
- Enforced Windows reparse-point refusal, disk-file verification, and protected current-user-only DACLs for `hew-pkg` secret files and restricted atomic writes (`mode & 0o077 == 0`).
- Escaped embedded quotes, trailing backslashes (Win32 argv rules), and shell metacharacters (`%`, `$`, backticks, newlines) in `hew-pkg`'s Windows `shell_word_with` quoting helper.
- Sanitized raw HTML events and rejected unsafe URL schemes (`javascript:`, `data:`, `vbscript:`) in `hew doc` Markdown and `--site-config` output.
- Replaced `cmd /C start ""` with `explorer.exe` when opening generated documentation on Windows to avoid shell metacharacter interpretation.
- Passed runtime search path entries with `-Xlinker -rpath -Xlinker <dir>` in `hew-cli/src/link.rs` so commas in directory paths are preserved literally.
- Validated `flags` in `hew agent mcp` against the tool's advertised shared flag sets, rejected `flags` when omitted from the schema, rejected `-C`/`--`/`--watch`, and emitted `-C=<dir>`.
