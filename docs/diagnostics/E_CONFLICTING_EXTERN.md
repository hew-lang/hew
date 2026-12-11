# E_CONFLICTING_EXTERN

Two `extern` declarations name the same foreign symbol with different
signatures.

Each foreign symbol is one function in the linked program, so every
declaration of it must agree on its parameters, result and ownership.

## Example

```hew,compile_fail
extern "C" {
    fn abs(value: i32) -> i32;
}

extern "C" {
    fn abs(value: i64) -> i64;
}

fn main() {}
```

## How to fix

Declare the symbol once, with its real C signature, and convert values at the
call site.

```hew,no_run
extern "C" {
    fn abs(value: i32) -> i32;
}

fn main() {
    let wide: i64 = -3;
    println(unsafe { abs(wide as i32) });
}
```
