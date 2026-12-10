# E_FAILS_UNIT_ARROW

A function that returns nothing but can fail wrote `-> ()` before `fails`.

A function whose only outcome is success or a failure is written with `fails`
alone: `fn save(path: string) fails string`. The `-> ()` is implied.

## Example

```hew,compile_fail
fn save(path: string) -> () fails string {
    if path.is_empty() { return error "empty path"; }
}

fn main() {}
```

## How to fix

Remove `-> ()`.

```hew
fn save(path: string) fails string {
    if path.is_empty() { return error "empty path"; }
}

fn main() {
    println(save("out.txt").is_ok());
}
```
