# E_CAPTURE_INFERRED

A closure spelled out how it captures a variable with the retired `capture(var
...)` prefix.

A closure works out from its body which variables it reads and which it writes,
so there is nothing to declare. Writes inside a closure change the closure's
own copy of the variable.

## Example

```hew,compile_fail
fn main() {
    var total = 0;
    let add = capture(var total) |n: i64| { total = total + n; };
    add(1);
}
```

## How to fix

Remove the `capture(...)` prefix.

```hew
fn main() {
    let base = 10;
    let add = |n: i64| base + n;
    println(add(1));
}
```
