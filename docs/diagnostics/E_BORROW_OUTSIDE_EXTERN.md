# E_BORROW_OUTSIDE_EXTERN

`&T` was written outside an `extern` function signature.

Hew values are owned and passed by value, with the compiler deciding when to
copy. The borrowed view `&T` exists only to describe foreign functions that
read memory they do not own, so it may appear only in the parameter types of
an `extern` declaration.

## Example

```hew,compile_fail
fn length(text: &string) -> i64 {
    text.len()
}

fn main() {}
```

## How to fix

Write the plain type. The function receives the value without taking it away
from the caller.

```hew
fn length(text: string) -> i64 {
    text.len()
}

fn main() {
    let name = "Ada";
    println(length(name));
    println(name);
}
```
