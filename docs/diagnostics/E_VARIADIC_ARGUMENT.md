# E_VARIADIC_ARGUMENT

A value passed through the `...` of a variadic `extern` function has no C
representation there.

A C variadic function such as `printf` reads each argument after its named
parameters as a C scalar or pointer, as its format describes. Hew passes
integers, floating-point numbers, `bool`, raw pointers and `#[opaque]`
handles that way, after C's default argument promotions: `bool`, `i8`, `i16`,
`u8` and `u16` become `i32` and `f32` becomes `f64`. A `char`, a `string`,
`bytes`, a record or a collection has no such form.

## Example

```hew,compile_fail
extern "C" {
    fn printf(fmt: *const u8, ...) -> i32;
}

fn greet(fmt: *const u8, name: string) -> i32 {
    unsafe { printf(fmt, name) }
}

fn main() {}
```

## How to fix

Pass a C scalar or pointer. A `string` is not a C string; pass a
NUL-terminated `*const u8` that C code produced, and convert other values
with `as`.

```hew,no_run
extern "C" {
    fn printf(fmt: *const u8, ...) -> i32;
}

fn greet(fmt: *const u8, name: *const u8, initial: char) -> i32 {
    unsafe { printf(fmt, name, initial as u32) }
}

fn main() {}
```
