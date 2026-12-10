# E_PATH_LEGACY_SEPARATOR

A path used the removed `::` separator.

Paths are dotted: `Colour.Red`, `std.fs.read`.

## Example

```hew,compile_fail
enum Colour { Red; Green; }

fn main() {
    let c = Colour::Red;
}
```

## How to fix

Replace `::` with `.`.

```hew
enum Colour { Red; Green; }

fn main() {
    let c = Colour.Red;
    println(c == Colour.Green);
}
```
