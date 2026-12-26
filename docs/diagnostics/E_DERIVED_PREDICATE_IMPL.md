# E_DERIVED_PREDICATE_IMPL

`Send`, `Sync` or `Num` was implemented by hand.

The compiler derives `Send` and `Sync` from a type's fields (§3.3.1): a record
is `Send` exactly when every field is. A written impl would let a value that
shares unsynchronized state, such as an `Rc`, cross an actor boundary.

## Example

```hew,compile_fail
type Cell { slot: Rc<i64>; }

impl Send for Cell {}

fn main() {}
```

## How to fix

Delete the impl and give the type fields that are `Send`, for example by
holding the value itself instead of an `Rc` to it.

```hew
type Cell { slot: i64; }

fn keep<T: Send>(value: T) -> T { value }

fn main() {
    println(keep(Cell { slot: 4 }).slot);
}
```

## `Num`

`Num` holds exactly for the built-in integer and float types (§12.1), the
types `math.abs`, `math.min` and `math.max` have an operation for. No other
type can be made `Num`.

```hew,compile_fail
type Meters { value: f64; }

impl Num for Meters {}

fn main() {}
```

Call the math functions on the field instead, or write the operation for the
type yourself.

```hew
import std.math;

type Meters { value: f64; }

fn shorter(a: Meters, b: Meters) -> Meters {
    Meters { value: math.min(a.value, b.value) }
}

fn main() {
    println(shorter(Meters { value: 2.5 }, Meters { value: 1.5 }).value);
}
```
