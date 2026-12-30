# E_EXTERN_ABI

A foreign declaration uses an unsupported ABI or a type with no C representation.

An `extern` declaration must match the function on the other side of
the boundary. A Hew tuple has no C representation, even when each of
its elements does.

## Example

```hew,compile_fail
extern "C" {
    fn set_point(point: (i64, i64));
}

fn main() {}
```

## How to fix

Use `extern "C"` for a C function that cannot unwind across Hew frames.
Reserve `extern "rt"` for stable Hew runtime symbols. If the C function
takes two integers, declare them separately. If necessary, write a C
wrapper that accepts those arguments.

```hew
extern "C" {
    fn set_point(x: i64, y: i64);
}

fn main() {}
```

For fields of a `#[repr(C)]` record, use C scalars, raw pointers to
C-compatible types or other `#[repr(C)]` records.
