# E_DYN_SLOT_SUSPENDS

A trait method that may suspend was used through a `dyn Trait` whose method is
declared as never suspending.

Calling a method through `dyn Trait` must not suspend the caller unless the
trait says it may. An implementation that waits on an actor reply, sleeps or
otherwise suspends cannot fill a plain trait method slot.

## Example

```hew,compile_fail
actor Store { receive fn get() -> i64 { 1 } }
trait Source { fn read(self) -> i64; }
type Remote { store: Store; }
impl Source for Remote {
    fn read(self) -> i64 { self.store.get().expect("get") }
}
fn use_source(source: dyn Source) -> i64 { source.read() }
fn main() {
    let store = spawn Store;
    println(use_source(Remote { store }));
}
```

## How to fix

Declare the trait method `fn[suspends]` so callers through `dyn Trait` expect
it to suspend. Implementations keep a plain `fn`.

```hew
actor Store {
    receive fn get() -> i64 { 1 }
}

trait Source {
    fn[suspends] read(self) -> i64;
}

type Remote { store: Store; }

impl Source for Remote {
    fn read(self) -> i64 {
        self.store.get().expect("get")
    }
}

fn use_source(source: dyn Source) -> i64 {
    source.read()
}

fn main() {
    let store = spawn Store;
    println(use_source(Remote { store }));
}
```
