# E_BREAK_VALUE

`break` was given a value.

Loops in Hew are statements and never produce a value, so `break` takes no
operand. It may name a label (`break @outer`) but not carry a result.

## Example

```hew,compile_fail
fn main() {
    var total: i64 = 0;
    loop {
        total = 1;
        break total;
    }
    println(total);
}
```

## How to fix

Assign the result to a variable before `break`, or return it from a function.

```hew
fn main() {
    var total: i64 = 0;
    loop {
        total = 1;
        break;
    }
    println(total);
}
```
