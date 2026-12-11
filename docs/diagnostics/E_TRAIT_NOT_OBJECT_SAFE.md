# E_TRAIT_NOT_OBJECT_SAFE

A trait was used as `dyn Trait`, but one of its methods cannot be called
through a trait object.

A `dyn Trait` value hides its concrete type, so each method must be callable
without knowing it. A method that returns `Self`, a generic method, or an
associated function without `self` cannot be, and the message names the
method.

## Example

```hew,compile_fail
trait Copier {
    fn duplicate(self) -> Self;
}

type Item { id: i64; }

impl Copier for Item {
    fn duplicate(self) -> Item { Item { id: self.id } }
}

fn main() {
    let boxed: dyn Copier = Item { id: 1 };
}
```

## How to fix

Use a generic parameter (`T: Copier`) instead of `dyn Copier`, or change the
method so it does not need the concrete type, for example by returning a
`dyn` value or a plain type.

```hew
trait Copier {
    fn duplicate(self) -> Self;
}

type Item { id: i64; }

impl Copier for Item {
    fn duplicate(self) -> Item { Item { id: self.id } }
}

fn twice<T: Copier>(value: T) -> T {
    value.duplicate()
}

fn main() {
    println(twice(Item { id: 1 }).id);
}
```
