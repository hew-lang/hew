# E_NOT_COMPARABLE

Two values are compared with `==`, `!=`, `<` or similar, but their type has no equality or ordering.

`==` and `!=` need an `Eq` implementation for the operand type, and `<`, `<=`,
`>` and `>=` need `PartialOrd`. Records and enums get them only when every
member has them, and some types (functions, actor handles, opaque runtime
values) never do. An `indirect enum` has them only through its own `impl`.
Inside a generic function the type parameter needs the bound before it can be
ordered. A trait default may use `==` on `Self`, a trait parameter or an
associated type; an impl that inherits it must supply a type with `Eq`, or
override the default.

## Example

```hew,compile_fail
fn largest<T>(a: T, b: T) -> T {
    if a > b { a } else { b }
}

fn main() {
    println(largest(3, 7));
}
```

## How to fix

Add the bound the comparison needs, or compare a member that has it.

```hew
fn largest<T: PartialOrd>(a: T, b: T) -> T {
    if a > b { a } else { b }
}

fn main() {
    println(largest(3, 7));
}
```
