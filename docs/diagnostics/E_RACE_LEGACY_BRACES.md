# E_RACE_LEGACY_BRACES

`race` was written with braces.

`race [a(), b()]` starts its branches together and is a task; `await` it to get
the first result. The braced form was removed.

## Example

```hew,compile_fail
fn fast() -> i64 { 1 }
fn slow() -> i64 { 2 }

fn main() {
    let winner = race { fast(), slow() };
    println(winner);
}
```

## How to fix

Use brackets and await the race.

```hew
fn fast() -> i64 { 1 }
fn slow() -> i64 { 2 }

fn main() {
    let winner = await race [fast(), slow()];
    println(winner);
}
```
