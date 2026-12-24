# E_VISIBILITY_PRIVATE

A declaration that is private to its module was used from another module.

Items are private unless marked `pub`, and private items can only be used in
the module that declares them. The note points at the declaration. A private
trait's methods are private too, even on a value of a public type.

## Example

`shapes.hew`:

```hew,ignore
fn area(side: i64) -> i64 { side * side }
```

`main.hew`:

```hew,ignore
import "shapes.hew" as shapes;

fn main() {
    println(shapes.area(2));
}
```

## How to fix

Mark the declaration `pub` if other modules are meant to use it.

```hew,ignore
pub fn area(side: i64) -> i64 { side * side }
```
