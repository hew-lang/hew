# E_MACRO_ESCAPING_JUMP

A macro template's `return`, `?`, `break` or `continue` targets the caller's
code.

A jump written in a macro template may only target a function or loop that the
same template writes. A template that returns from, or breaks out of, the
caller's code would hide control flow at the call site.

## Example

```hew,compile_fail
macro bail_if {
    ($cond:expr) => expr {
        if $cond { return; }
    }
}

fn main() {
    bail_if!(true);
}
```

## How to fix

Make the macro produce a value and let the caller decide, or pass the jump in
as an argument so that it is visible at the call site.

```hew
macro bail_if {
    ($cond:expr, $fallback:expr) => expr {
        if $cond { $fallback } else { 0 }
    }
}

fn main() {
    println(bail_if!(true, 7));
}
```
