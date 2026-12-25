# E_MODULE_NOT_FOUND

An imported module was not found.

`import a.b` looks for `a/b.hew` next to the importing file, then in the
package and its dependencies. `import std.a` looks only in the standard
library. The message says which of these was searched, and the help line names
the module that a misspelled import most likely means, or the modules in the
folder that it names: `std.net.http` holds `std.net.http.server` and others,
and is not a module itself.

## How to fix

Check the spelling and the file's location. If the module belongs to another
package, add that package with `hew add`. If `hew.toml` already declares it, run
`hew pkg install`.
