# E_BREAK_OUTSIDE_LOOP

`break` or `continue` is used where there is no enclosing loop.

`break` and `continue` act on the innermost `loop`, `while` or `for`. A
closure or generator body starts a new function, so a loop around it does
not count.

## Example

```hew,compile_fail
fn main() {
    let ready = true;
    if ready {
        break;
    }
}
```

## How to fix

Move the statement inside a loop, or use `return` to leave the function.

```hew
fn main() {
    let ready = true;
    if ready {
        return;
    }
}
```
