# E_ASSOC_ITEM_AMBIGUOUS

A trait-qualified item names a trait that more than one import provides.

`Trait.item` looks the trait up by name. If two imported modules both export a
trait of that name, the compiler cannot tell which one you mean.

## Example

With modules `shapes` and `drawing` that each export a trait `Render`:

```hew,ignore
import shapes.{Render};
import drawing.{Render};

fn main() {
    let text = Render.describe();
}
```

## How to fix

Qualify the trait with its module, for example `shapes.Render.describe()`, or
import only one of the traits by name.
