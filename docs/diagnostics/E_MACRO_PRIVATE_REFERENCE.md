# E_MACRO_PRIVATE_REFERENCE

A public macro refers to a private item or private macro.

A `pub macro` expands in other modules, where private items of the defining
module are not visible. The macro may refer only to public items and public
macros.

## Example

```hew,compile_fail
fn secret() -> i64 { 42 }

pub macro reveal {
    () => expr { secret() }
}

fn main() {
    println(reveal!());
}
```

## How to fix

Make the referenced item public, or make the macro private.

```hew
pub fn secret() -> i64 { 42 }

pub macro reveal {
    () => expr { secret() }
}

fn main() {
    println(reveal!());
}
```
