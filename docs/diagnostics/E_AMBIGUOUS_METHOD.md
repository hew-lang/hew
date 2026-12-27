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

Name the trait you mean: `Trait.method(value)` calls that trait's method. Or
bound the parameter by only the trait it needs.

```hew
trait Named { fn name(self) -> string; }
trait Labelled { fn name(self) -> string; }

type Item { id: i64; }
impl Named for Item { fn name(self) -> string { "named" } }
impl Labelled for Item { fn name(self) -> string { "labelled" } }

fn show<T: Named + Labelled>(value: T) {
    println(Named.name(value));
    println(Labelled.name(value));
}

fn main() {
    show(Item { id: 1 });
}
```
