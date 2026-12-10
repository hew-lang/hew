# E_IMPORT_GLOB_REMOVED

An import used `*` to bring in every name of a module.

Glob imports were removed so that every name in a file has a visible source.
Import the names you use, or import the module and qualify its names.

## Example

```hew,compile_fail
import std.fs.*;

fn main() {}
```

## How to fix

Name what you need, or import the module itself.

```hew
import std.fs;

fn main() {
    println(fs.exists("/no/such/path"));
}
```
