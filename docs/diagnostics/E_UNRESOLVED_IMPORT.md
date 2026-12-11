# E_UNRESOLVED_IMPORT

An import names an item the module does not have, or a module that could not
be loaded.

`import module.{name}` brings in the listed names, and each must be declared
`pub` in that module. When a close spelling exists, the error suggests it. If
the whole module could not be loaded, the message says why.

## Example

```hew,compile_fail
import std.math.{sqroot};

fn main() {}
```

## How to fix

Name items the module declares, or import the module and call through it.

```hew
import std.math;

fn main() {
    println(math.sqrt(16.0));
}
```
