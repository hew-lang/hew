# E_BARE_VARIANT_EXPR

An enum variant was named on its own, without `.` or its enum's name.

Variant names live inside their enum, so a bare `Red` does not refer to
`Colour.Red`. Name the variant with a leading dot where the expected type
already says which enum it belongs to, or qualify it with the enum's name.

## Example

```hew,compile_fail
enum Colour { Red; Green; }

fn main() {
    let colour = Red;
    println(colour == Colour.Red);
}
```

## How to fix

Qualify the variant, or write `.Red` where the type is known:

```hew
enum Colour { Red; Green; }

fn main() {
    let colour = Colour.Red;
    let other: Colour = .Green;
    println(colour == other);
}
```
