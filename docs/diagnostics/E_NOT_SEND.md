# E_NOT_SEND

A value that cannot be shared safely was passed to another actor or task.

Actors and tasks run independently, so anything that crosses between them
must be `Send`: safe to hand over without both sides touching the same
memory. `Rc<T>`, closures that capture such values, and borrowed views are
not `Send`, because their reference counts or borrows are not safe to update
from two places at once.

## Example

```hew,compile_fail
actor Keeper {
    receive fn keep(value: Rc<i64>) {
        println(value.get());
    }
}

fn main() {
    let keeper = spawn Keeper;
    let _ = keeper.keep(Rc.new(1));
}
```

## How to fix

Send the value itself, or a copy of the data the other side needs, instead of
a shared reference to it.

```hew
actor Keeper {
    receive fn keep(value: i64) {
        println(value);
    }
}

fn main() {
    let keeper = spawn Keeper;
    let _ = keeper.keep(1);
}
```
