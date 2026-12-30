# E_HOOK_SIGNATURE

A lifecycle method has the wrong signature for its event.

The actor runtime supplies the arguments to each hook. A hook cannot
declare type parameters or a `where` clause.

## Example

```hew,compile_fail
actor Worker {
    #[on(start)]
    fn ready(id: i64) { println(id); }
}

fn main() {}
```

## How to fix

For `start` and `stop`, take no arguments and use actor fields directly.
For `crash`, take a `CrashInfo` and return a `CrashAction`. For `link`,
take a `CrashNotification`. These types come from `std.failure`. For
`down`, take a `DownNotification` from `std.link_monitor`. Only the
crash hook returns a value.

```hew
actor Worker {
    let id: i64;

    #[on(start)]
    fn ready() { println(id); }
}

fn main() {}
```
