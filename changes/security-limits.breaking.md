### Behaviour changes

#### Standard library API

**The HTTP client refuses a redirect from `https://` to `http://`.** The
request fails instead of sending its headers over a connection that anyone on
the path can read. Request the final address directly if a server you trust
still redirects this way.

**`std.crypto.password` refuses extreme costs.** `password.hash` returns
`PasswordError.InvalidCost` for a `cost` above 100, and `password.verify` for a stored hash that asks for more
than 1 GiB of memory, 100 iterations or 16 lanes. Lower the cost before
upgrading if a program uses more, and hash those passwords again.

**A test is refused for every host operation it can reach.** That now includes
one behind a value's `close()` or `#[on(abandon)]` method, a one-way send, or
an actor's hooks and `#[every]` handlers. A spawned actor's other handlers
count only when something sends to them. Operators and `Clone`, `Display`,
`From`, `Eq`, `Ord` and `Hash` methods count for every type whose values the
test handles, whether or not it runs them, and so do the functions stored in
fields that such a method calls. Mark such a test `#[real_time]`.

**`std.text.template` nests blocks at most 64 deep.** A template with more
nested `{{if}}` and `{{range}}` blocks fails with
`TemplateError.MaxDepthExceeded`.

**`log.field` replaces spaces, `=`, quotes and control characters in a key with
`_`.** `log.field("user name", 1)` writes `user_name=1`, where it wrote
`user name=1`. Update searches and dashboards that look for the old key.

**A log message stays text.** With JSON output, `key=value` words inside the
message used to become fields of their own; only the values passed as fields do
now, so pass `log.info("done", [log.field("id", id)])` instead of writing
`id=7` into the message. With text output, a line break or other control
character in a message prints as an escape such as `\n`, and a field value that
needs quotes keeps them: `user="John Doe"`.

#### Package manager

**`[native]` takes compiler flags from a known list.** `cflags`, `cxxflags` and
`asflags` accept `-std=`, `-O`, `-g`, `-W<name>`, `-D`, `-U`, `-I`, `-isystem`,
`-pthread`, `-m<feature>` and the `-f` flags that only change how the package's
own sources compile; [the manifest reference](../docs/package-manifest.md) has the
list. A build stops at any other flag and names it. Name libraries in
`link-libs` and their directories in `lib-dirs` instead of passing linker flags.
A `pkg-config` entry is the name of an installed package, not the path of a
`.pc` file.

**A package archive holds only file names that every system can store.** An
install refuses an archive whose paths contain a backslash, a control character
or any of `:<>"|?*`, end in a dot or a space, differ only in case, or use a name that
Windows reserves, such as `aux.hew` or `com0`. `hew pkg publish` refuses to
make one. Rename the file and publish a new version.
