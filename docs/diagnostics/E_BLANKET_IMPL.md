# E_BLANKET_IMPL

An inherent impl targets a bare type parameter.

`impl<T> T` would add methods to every type in every package. Inherent methods
belong to the one type an impl names; methods for many types come from a trait.

## Example

```hew,compile_fail
impl<T: Display> T {
    fn shown(self) -> string { f"<{self}>" }
}

fn main() {}
```

## How to fix

Declare the methods in a trait and write a blanket impl of it.

```hew
trait Shown {
    fn shown(self) -> string;
}

impl<T: Display> Shown for T {
    fn shown(self) -> string { f"<{self}>" }
}

fn main() {
    println(5.shown());
}
```
