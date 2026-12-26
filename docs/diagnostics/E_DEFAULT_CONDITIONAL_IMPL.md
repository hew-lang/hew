# E_DEFAULT_CONDITIONAL_IMPL

An impl inherits a trait default that needs a trait its type has only
conditionally.

A trait default is compiled once for each impl that inherits it. When its body
renders a value whose `Display` rests on `Self` satisfying a trait, and the
impl's type has that trait only through a conditional impl the inheriting
impl's bounds do not meet, the body has no impl to call. Rendering means an
f-string interpolant or the argument of `println`, `print` or `to_string`. The
value is `self` itself, through a `where Self: Display` clause or a `Display`
supertrait, or a value such as `Wrap { v: self }` whose `Display` impl needs
`Self: Display`. With `impl<T: Display> Display for Wrap<T>`, an
`impl<T> Show for Wrap<T>` does not bound `T`, so `Wrap<T>` is not always
`Display`.

A default that renders nothing that rests on `Self`, passes `self` to a bounded
function, or calls `fmt` is not affected. Neither is one whose receiver has
`Display` unconditionally, even when its clause names a trait the receiver has
only conditionally.

## Example

```hew,compile_fail
trait Show {
    fn show(self) -> string where Self: Display { f"<{self}>" }
}

type Wrap<T> { v: T; }

impl<T: Display> Display for Wrap<T> {
    fn fmt(self) -> string { f"W({self.v})" }
}

impl<T> Show for Wrap<T> {}

fn main() {}
```

## How to fix

Bound the impl's parameters so that the type has the trait wherever the impl
applies. To keep the impl for every `T`, write the method in the impl instead,
with `where T: Display` if its body needs `Display`.

```hew
trait Show {
    fn show(self) -> string where Self: Display { f"<{self}>" }
}

type Wrap<T> { v: T; }

impl<T: Display> Display for Wrap<T> {
    fn fmt(self) -> string { f"W({self.v})" }
}

impl<T: Display> Show for Wrap<T> {}

fn main() {
    println(Wrap { v: 3 }.show());
}
```
