# E_NOT_MUTABLE

A value was changed through a binding that was declared immutable.

A `let` binding cannot be reassigned, and neither can its fields or elements.
Methods that change their receiver, such as `push` on a `Vec`, need a
receiver declared with `var`.

## Example

```hew,compile_fail
fn main() {
    let total = 0;
    total = total + 5;
    println(total);
}
```

## How to fix

Declare the binding with `var` when it is meant to change.

```hew
fn main() {
    var total = 0;
    total = total + 5;
    println(total);
}
```
