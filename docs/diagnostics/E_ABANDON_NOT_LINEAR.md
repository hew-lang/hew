# E_ABANDON_NOT_LINEAR

`#[on(abandon)]` marks a method of a type that is not `#[linear]`.

Only a linear value has an abandonment action. Any other value is released
without one, and a `#[resource]` type releases through its `close`.

## Example

```hew,compile_fail
type Counter { hits: i64; }

impl Counter {
    #[on(abandon)]
    fn reset(consume self) { println(self.hits); }
}

fn main() {
    let counter = Counter { hits: 1 };
    counter.reset();
}
```

## How to fix

Remove the marker, or make the type `#[linear]` if every value must be
consumed explicitly.

```hew
type Counter { hits: i64; }

impl Counter {
    fn reset(consume self) { println(self.hits); }
}

fn main() {
    let counter = Counter { hits: 1 };
    counter.reset();
}
```
