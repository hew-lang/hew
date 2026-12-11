# E_ARGUMENT_COUNT

A call, type or pattern was given a different number of arguments than its
declaration takes.

A function call must supply one argument for each parameter without a
default. A generic type, function or actor written with explicit type
arguments must supply one for each type parameter. The message gives both
counts.

## Example

```hew,compile_fail
fn area(width: i64, height: i64) -> i64 {
    width * height
}

fn main() {
    println(area(3));
}
```

## How to fix

Supply exactly the arguments the declaration takes.

```hew
fn area(width: i64, height: i64) -> i64 {
    width * height
}

fn main() {
    println(area(3, 4));
}
```
