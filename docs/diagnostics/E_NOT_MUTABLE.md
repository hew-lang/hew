# E_NOT_MUTABLE

An assignment or method call tried to change a read-only value.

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

Some operations are read-only even on a mutable binding. To change a
range bound, assign a new range. Indexing through the `Index` trait
returns a value. Use a method that updates the collection to write to it.

```hew
fn main() {
    var total = 0;
    total = total + 5;
    println(total);
}
```
