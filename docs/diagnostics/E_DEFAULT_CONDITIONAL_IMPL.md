# E_DEFAULT_CONDITIONAL_IMPL

An impl inherits a trait default that needs a trait its type has only
conditionally.

A trait default is compiled once for each impl that inherits it. When its body
renders `self` through a `where Self: Display` clause, as `f"{self}"` and
`println(self)` do, and
the impl's type has `Display` only through a conditional impl, such as
`impl<T: Display> Display for Wrap<T>`, that the inheriting impl does not bound
`T` for, the body has no `Display` to call. A default that does not render
`self` is not affected.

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
