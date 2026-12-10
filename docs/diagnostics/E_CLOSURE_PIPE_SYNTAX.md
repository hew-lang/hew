# E_CLOSURE_PIPE_SYNTAX

A closure used a removed spelling, or its parameter list could not be read.

Closures are written `|params| body`. The older `(params) => body` and `move
(params) => body` forms were removed, and a closure needs a body.

## Example

```hew,compile_fail
fn main() {
    let double = (x: i64) => x * 2;
    println(double(2));
}
```

## How to fix

Use the pipe form.

```hew
fn main() {
    let double = |x: i64| x * 2;
    println(double(2));
}
```
