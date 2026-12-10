# E_MACRO_CAPTURED_JUMP

A `return`, `?`, `break` or `continue` passed into a macro would end up
somewhere it cannot reach.

Control flow written by the caller keeps its meaning: a `return` in a macro
argument returns from the caller's function, and a `break` breaks the caller's
loop. If the template places that argument inside a function or closure it
writes, or outside any caller loop, the jump can no longer reach its target.

## Example

```hew,compile_fail
macro in_helper {
    ($value:expr) => expr {
        {
            let compute = || $value;
            compute()
        }
    }
}

fn find() -> i64 {
    let n = in_helper!(return 1);
    n
}

fn main() {}
```

## How to fix

Have the template place the argument directly in the caller's code, or keep the
jump out of the macro argument.

```hew
macro or_zero {
    ($value:expr) => expr {
        {
            let result = $value;
            result
        }
    }
}

fn find(found: bool) -> i64 {
    let n = or_zero!(if found { 1 } else { return 0; });
    n
}

fn main() {
    println(find(true));
}
```
