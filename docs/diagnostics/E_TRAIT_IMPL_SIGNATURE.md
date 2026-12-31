# E_TRAIT_IMPL_SIGNATURE

A method in an `impl Trait for Type` block does not have the signature the
trait declares.

Each method must take the same parameters, with the same types and receiver,
and return the same type as the trait's declaration, with `Self` replaced by
the implementing type. An implementation inherits default arguments from
the trait. Write each default only on the trait declaration.

The same error reports a required method that the impl leaves out when the
type's own method of that name cannot stand in for it: its signature or receiver
differs, it is private to another module, or it asks more of the type's
parameters than the impl does. Write the method in the impl.

## Example

```hew,compile_fail
trait Area {
    fn area(self) -> i64;
}

type Square { side: i64; }

impl Area for Square {
    fn area(self, scale: i64) -> i64 {
        self.side * self.side * scale
    }
}

fn main() {}
```

## How to fix

Match the trait's signature exactly. Put extra inputs in the type or in a
separate method.

```hew
trait Area {
    fn area(self) -> i64;
}

type Square { side: i64; }

impl Area for Square {
    fn area(self) -> i64 {
        self.side * self.side
    }
}

fn main() {
    println(Square { side: 3 }.area());
}
```
