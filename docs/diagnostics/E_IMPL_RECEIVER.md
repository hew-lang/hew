# E_IMPL_RECEIVER

An `impl` was written for a type that cannot have one yet.

Impls for function types, `()` and `dyn Trait` are not supported yet; use a
record that holds the value.

Only the standard library can add inherent methods to built-in types such as
`Option<T>`. To add a method to one of these types, declare a trait and
implement that trait for the type.

## Example

```hew,compile_fail
trait Run { fn run(self) -> i64; }

impl Run for fn(i64) -> i64 {
    fn run(self) -> i64 { self(1) }
}

fn main() {}
```

## How to fix

Declare a record that holds the value and write the impl for the record.

```hew
trait Run { fn run(self) -> i64; }

type Callback { call: fn(i64) -> i64; }

impl Run for Callback {
    fn run(self) -> i64 { (self.call)(1) }
}

fn main() {
    println(Callback { call: |x| x + 1 }.run());
}
```
