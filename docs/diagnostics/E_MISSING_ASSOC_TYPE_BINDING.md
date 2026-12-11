# E_MISSING_ASSOC_TYPE_BINDING

A `dyn Trait` type leaves out an associated type the trait declares.

A trait object must say what each of its trait's associated types is, so
that its methods have known types. `Iterator` has an associated `Item`, so a
trait object over it is written `dyn Iterator<Item = i64>`.

## Example

```hew,compile_fail
fn first(values: dyn Iterator) -> i64 {
    0
}

fn main() {}
```

## How to fix

Bind every associated type in the `dyn` type.

```hew,ignore
fn first(values: dyn Iterator<Item = i64>) -> i64 {
    0
}
```
