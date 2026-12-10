# E_DUPLICATE_PARAMETER

Two parameters of one function have the same name.

Each parameter must have its own name so the body can tell them apart.

## Example

```hew,compile_fail
fn add(x: i64, x: i64) -> i64 { x }

fn main() {}
```

## How to fix

Rename one of the parameters.

```hew
fn add(x: i64, y: i64) -> i64 { x + y }

fn main() { println(add(1, 2)); }
```
