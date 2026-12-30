# E_RECURSIVE_ALIAS

A type alias or associated type depends on its own definition.

The compiler follows aliases until it reaches the type they name. Here
looking up `Count` leads through `Total` and back to `Count`.

## Example

```hew,compile_fail
type Count = Total;
type Total = Count;

fn main() {}
```

## How to fix

Break the cycle by naming a type that does not depend on the alias.
In a trait implementation, check that the definition of an associated
type such as `Self.Item` does not lead back to `Self.Item`.

```hew
type Count = i64;
type Total = Count;

fn main() {
    let total: Total = 3;
    println(total);
}
```
