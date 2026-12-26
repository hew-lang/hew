# E_DERIVED_PREDICATE_IMPL

`Send` or `Sync` was implemented by hand.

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
