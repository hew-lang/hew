# E_AMBIGUOUS_METHOD

A method call matches methods of the same name from more than one trait.

When a value's type implements, or is bounded by, two traits that both
declare a method with the called name, `value.name()` does not say which one
is meant. The message lists the traits that declare it.

## Example

```hew,compile_fail
trait Named { fn name(self) -> string; }
trait Labelled { fn name(self) -> string; }

type Item { id: i64; }
impl Named for Item { fn name(self) -> string { "named" } }
impl Labelled for Item { fn name(self) -> string { "labelled" } }

fn show<T: Named + Labelled>(value: T) {
    println(value.name());
}

fn main() {
    show(Item { id: 1 });
}
```

## How to fix

Call the method through the trait that declares the one you mean, or bound
the parameter by only the trait it needs.

```hew
trait Named { fn name(self) -> string; }
trait Labelled { fn name(self) -> string; }

type Item { id: i64; }
impl Named for Item { fn name(self) -> string { "named" } }
impl Labelled for Item { fn name(self) -> string { "labelled" } }

fn show<T: Named>(value: T) {
    println(value.name());
}

fn main() {
    show(Item { id: 1 });
}
```
