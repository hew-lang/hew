# E_RACE_REMOVED

The `race` expression has been retired. The keyword remains reserved.

## Example

```hew,compile_fail
fn ready() -> i64 { 7 }

fn main() {
    println(await race [ready()]);
}
```

## How to fix

Replace either `await race [a(), b()]` or `race { a(), b() }` with a
`select` that has one arm per call. It returns the first completion,
including an ordinary `Err`. Losing calls are cancelled and drained
before the result becomes available.

```hew
fn ready() -> i64 { 7 }
fn other() -> i64 { 9 }

fn main() {
    let winner = select {
        value from ready() => value,
        value from other() => value,
    };
    println(winner);
}
```

To start the wait now and await its result later, put the `select` in a
`fork` block. An existing task handle in a losing arm stays owned by its
scope. Use `std.concurrency.first_ok` when a failure should leave the
other operations running until one succeeds or all have failed.
