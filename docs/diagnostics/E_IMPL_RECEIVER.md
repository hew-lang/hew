# E_IMPL_RECEIVER

An `impl` was written for a type that cannot have one yet.

Impls for tuples, arrays, function types, `()` and `dyn Trait` are not
supported yet. Trait impls for `instant`, and impls for a type that holds one
such as `Vec<instant>`, are not supported yet either; use a record that holds
the value, such as `type Deadline { at: instant; }`.

## Example

```hew,compile_fail
trait Total { fn total(self) -> i64; }

impl Total for (i64, i64) {
    fn total(self) -> i64 { self.0 + self.1 }
}

fn main() {}
```

## How to fix

Declare a record that holds the value and write the impl for the record.

```hew
trait Total { fn total(self) -> i64; }

type Pair { a: i64; b: i64; }

impl Total for Pair {
    fn total(self) -> i64 { self.a + self.b }
}

fn main() {
    println(Pair { a: 1, b: 2 }.total());
}
```
