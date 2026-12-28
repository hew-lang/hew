# E_SUPERTRAIT_CYCLE

A trait is, directly or through others, its own supertrait.

A supertrait says what a type must already be before it can have the trait
(§3.8). If `Left` needs `Right` and `Right` needs `Left`, no impl of either
could come first, so the declaration is refused. The error names the cycle in
order, such as `Left → Right → Left`.

## Example

```hew,compile_fail
trait Left: Right {
    fn left(self) -> i64;
}

trait Right: Left {}

fn main() {}
```

## How to fix

Keep supertraits in one direction. Move what both traits share into a trait
that neither one names as its subtrait.

```hew
trait Base {
    fn left(self) -> i64;
}

trait Left: Base {}

trait Right: Base {}

fn main() {}
```
