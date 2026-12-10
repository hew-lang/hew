# E_MACRO_ARGUMENTS

A built-in macro was called with the wrong arguments.

Each built-in macro takes a fixed form: `location!()` takes nothing,
`stringify!(expression)` takes one expression, and `include_str!`,
`include_bytes!` and `embed!` take one string literal path. The path must be a
literal, because the file is read while compiling.

## Example

```hew,compile_fail
fn main() {
    let here = location!("main");
    println(here.line);
}
```

## How to fix

Call the macro with the arguments it takes.

```hew
fn main() {
    let here = location!();
    println(here.line);
}
```
