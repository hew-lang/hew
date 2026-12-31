### Behaviour changes

#### Standard library API

**The HTTP client refuses a redirect from `https://` to `http://`.** The
request fails instead of sending its headers over a connection that anyone on
the path can read. Request the final address directly if a server you trust
still redirects this way.

**A WebSocket server holds at most 1,024 open connections.** A client beyond
that waits until another one closes. Run more servers, each on its own port, if
a program needs more.

**`std.crypto.password` refuses extreme costs.** `password.hash` fails for a
`cost` above 100, and `password.verify` for a stored hash that asks for more
than 1 GiB of memory, 100 iterations or 16 lanes. Lower the cost before
upgrading if a program uses more, and hash those passwords again.

**An empty input is no longer a valid gzip stream.** Decompressing zero bytes
as `Format.Gzip` returns `CompressError.CorruptInput`; it returned empty bytes
before. Check for empty input first where it is expected.

**`std.text.template` nests blocks at most 64 deep.** A template with more
nested `{{if}}` and `{{range}}` blocks fails with
`TemplateError.MaxDepthExceeded`.

**`log.field` replaces spaces, `=`, quotes and control characters in a key with
`_`.** `log.field("user name", 1)` writes `user_name=1`, where it wrote
`user name=1`. Update searches and dashboards that look for the old key.

#### Package manager

**`[native]` flags can no longer change the compiler driver or the linker.**
`cflags`, `cxxflags` and `asflags` refuse `@file`, `-B`, `-specs`, `-Wl,`,
`-Xlinker`, `-Xclang`, `-fplugin`, `-wrapper`, `-plugin`, `-load` and `-o`.
Name the libraries to link in the manifest instead of passing linker flags.
