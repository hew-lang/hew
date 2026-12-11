# E_UNDEFINED_VARIABLE

A name was used as a value, but nothing by that name is in scope.

A binding exists from its `let` or `var` to the end of the block that holds
it, and a parameter exists inside its function. The name may be misspelled,
used before it is declared, declared in a block that has already ended, or
declared in a file this file does not import. When a close spelling exists,
the error suggests it.

## Example

```hew,compile_fail
fn main() {
    let count = 3;
    println(cuont);
}
```

## How to fix

Use the name as it was declared, and make sure the declaration comes first
and its block is still open.

```hew
fn main() {
    let count = 3;
    println(count);
}
```
