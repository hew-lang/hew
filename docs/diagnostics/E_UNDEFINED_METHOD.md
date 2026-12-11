# E_UNDEFINED_METHOD

A method was called on a value whose type has no method by that name.

A type's methods come from its `impl` blocks, from traits it implements, and
from the built-in methods of standard types. The name may be misspelled, the
method may belong to a trait whose module is not imported, or it may be an
associated function, which is called on the type (`Type.name(..)`) rather
than on a value.

## Example

```hew,compile_fail
type Counter { value: i64; }

impl Counter {
    fn current(self) -> i64 { self.value }
}

fn main() {
    let counter = Counter { value: 1 };
    println(counter.curent());
}
```

## How to fix

Call a method the type provides, or add the method to an `impl` block for the
type.

```hew
type Counter { value: i64; }

impl Counter {
    fn current(self) -> i64 { self.value }
}

fn main() {
    let counter = Counter { value: 1 };
    println(counter.current());
}
```
