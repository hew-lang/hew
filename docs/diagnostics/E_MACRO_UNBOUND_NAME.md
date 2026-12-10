# E_MACRO_UNBOUND_NAME

A macro template refers to a name that does not exist where the macro is
defined.

Names in a template that are not captures resolve in the module that defines
the macro, not where it is called. A template that names something undefined is
an error even if the macro is never used.

## Example

```hew,compile_fail
macro doubled {
    ($value:expr) => expr { helper($value) }
}

fn main() {}
```

## How to fix

Define or import the name in the macro's module, or pass it in as a capture.

```hew
fn helper(value: i64) -> i64 { value * 2 }

macro doubled {
    ($value:expr) => expr { helper($value) }
}

fn main() {
    println(doubled!(21));
}
```
