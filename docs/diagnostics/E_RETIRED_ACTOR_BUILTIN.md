# E_RETIRED_ACTOR_BUILTIN

An actor operation was called by its former name.

Use `stop` to request shutdown of an actor or supervisor and `stopped` to
wait for it to finish. These operations replace `close`, `closed` and
`supervisor_stop`. For `supervisor_child`, access the declared child by
name on the supervisor handle.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    close(bell);
    stopped(bell);
}
```

## How to fix

Request shutdown with `stop`.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    stop(bell);
    stopped(bell);
}
```
