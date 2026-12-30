# E_SERVICE_INTERFACE

An interface declaration or its use by an actor is invalid.

An interface can inherit several parents. Keep inheritance free of
cycles and give each inherited operation one signature. Omit attributes
and default arguments from interface operations. Use concrete types
or the interface's own type parameters for inherited signatures.

An actor can publish one interface. A record cannot serve as an
interface, and an interface takes positional type arguments without
associated type bindings.

## Example

```hew,compile_fail
interface Reader { receive fn read() -> i64; }
interface Writer { receive fn write(n: i64); }

actor Store: Reader + Writer {
    receive fn read() -> i64 { 1 }
    receive fn write(n: i64) {}
}

fn main() {}
```

## How to fix

Name a single `interface` in the actor header. To publish several sets
of operations together, combine their interfaces first.

```hew
interface Reader { receive fn read() -> i64; }
interface Writer { receive fn write(n: i64); }

interface Storage: Reader + Writer {}

actor Store: Storage {
    receive fn read() -> i64 { 1 }
    receive fn write(n: i64) {}
}

fn main() {}
```
