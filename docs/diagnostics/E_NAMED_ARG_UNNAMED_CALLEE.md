# E_NAMED_ARG_UNNAMED_CALLEE

Named arguments were passed to a closure or function value.

Only declared functions, methods and constructors with named fields accept
named arguments. A closure or a function stored in a variable has a type like
`fn(i64, i64) -> i64`, which carries no parameter names, so its arguments are
positional.

## Example

```hew,compile_fail
fn main() {
    let add = |x: i64, y: i64| x + y;
    println(add(y: 1, x: 5));
}
```

## How to fix

Pass the arguments by position, or call a declared function.

```hew
fn add(x: i64, y: i64) -> i64 { x + y }

fn main() {
    let add_values = |x: i64, y: i64| x + y;
    println(add_values(5, 1));
    println(add(y: 1, x: 5));
}
```
