# E_SPAWN_TARGET

A spawn expression does not name a startable actor, supervisor or child.

A bare or module-qualified target must name a concrete actor or supervisor.
Omit empty braces on a module-qualified target. To start a new member on a
supervisor handle, name a `children` set and leave its type arguments to
the declaration.

## Example

```hew,compile_fail
type Bell {}

fn main() {
    let bell = spawn Bell;
    stop(bell);
    stopped(bell);
}
```

## How to fix

Declare an actor to start with `spawn`. For a record, construct the value directly.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    stop(bell);
    stopped(bell);
}
```
