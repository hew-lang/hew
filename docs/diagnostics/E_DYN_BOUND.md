# E_DYN_BOUND

A trait object has invalid or conflicting bounds.

A `dyn` type must give each associated type a single meaning. Here
`Item` has two bindings, so callers cannot tell what `read` returns.

## Example

```hew,compile_fail
trait Source {
    type Item;
    fn read(self) -> Self.Item;
}

fn take(source: dyn Source<Item = i64, Item = bool>) {}

fn main() {}
```

## How to fix

Bind each associated type once, using the name the trait declares.
When several bounds inherit a method from the same trait, give that
trait the same type arguments in every bound. Write predicates such as
`Send` without arguments or bindings.

```hew
trait Source {
    type Item;
    fn read(self) -> Self.Item;
}

fn take(source: dyn Source<Item = i64>) -> i64 {
    source.read()
}

fn main() {}
```
