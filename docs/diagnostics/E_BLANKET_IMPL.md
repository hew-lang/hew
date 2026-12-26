# E_BLANKET_IMPL

An impl targets a bare type parameter.

A method call selects an implementation by the receiver's type, so
`impl<T> Trait for T`, or an inherent `impl<T> T`, names no type the call could
select it for. Hew has no blanket impls.

## Example

```hew,compile_fail
trait Shown {
    fn shown(self) -> string;
}

impl<T: Display> Shown for T {
    fn shown(self) -> string { f"<{self}>" }
}

fn main() {}
```

## How to fix

Implement the trait for each type that needs it, or write a generic function
with the bound instead.

```hew
fn shown<T: Display>(value: T) -> string {
    f"<{value}>"
}

fn main() {
    println(shown(5));
}
```
