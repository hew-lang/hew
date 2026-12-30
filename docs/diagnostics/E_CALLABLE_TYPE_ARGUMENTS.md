# E_CALLABLE_TYPE_ARGUMENTS

Explicit type arguments do not select a function declaration.

A local binding or field holds a function value whose parameter types
are already fixed. Type arguments belong on the generic declaration's
name. For an associated function, the receiver type must also match the
`impl` that defines it.

## Example

```hew,compile_fail
fn main() {
    let twice = |n: i64| n * 2;
    let apply = twice<i64>;
    println(apply(5));
}
```

## How to fix

Remove the type arguments from the value.

```hew
fn main() {
    let twice = |n: i64| n * 2;
    let apply = twice;
    println(apply(5));
}
```
