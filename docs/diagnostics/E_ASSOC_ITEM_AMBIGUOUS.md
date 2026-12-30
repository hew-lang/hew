# E_ASSOC_ITEM_AMBIGUOUS

More than one trait or trait application could provide the associated item.

If two bounds on `T` both declare `Item`, qualify the projection with
the declaring trait. When the same trait appears with different type
arguments, choose one application for the projection. In a `dyn` type,
use a bound with a single declaration of the associated type.

`Trait.item` looks the trait up by name. If two imported modules both export a
trait of that name, the compiler cannot tell which one you mean.

## Example

```hew,compile_fail
trait Source { type Item; }
trait Sink { type Item; }

fn read<T: Source + Sink>(value: T.Item) {}

fn main() {}
```

An imported trait name can also be ambiguous when modules `shapes`
and `drawing` each export a trait `Render`.

```hew,ignore
import shapes.{Render};
import drawing.{Render};

fn main() {
    let text = Render.describe();
}
```

## How to fix

Choose a declaring trait for the associated type.

```hew
trait Source { type Item; }
trait Sink { type Item; }

fn read<T: Source + Sink>(value: <T as Source>.Item) {}

fn main() {}
```

For ambiguous imports, qualify the trait with its module, for example `shapes.Render.describe()`, or
import only one of the traits by name.
