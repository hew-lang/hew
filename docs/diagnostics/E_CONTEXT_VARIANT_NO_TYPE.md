# E_CONTEXT_VARIANT_NO_TYPE

A `.Variant` shorthand was used where no enum type is expected.

The shorthand `.Ready` names a variant of the enum or machine the context
expects, such as an annotated `let`, a parameter or a match on a known type.
With no expected type, the compiler cannot tell which enum it belongs to.

## Example

```hew,compile_fail
fn main() {
    let state = .Ready;
}
```

## How to fix

Annotate the binding with the enum type, or name the variant with its type.

```hew
enum Status {
    Ready;
    Busy;
}

fn main() {
    let state: Status = .Ready;
    let other = Status.Busy;
    match state {
        .Ready => println("ready"),
        .Busy => println("busy"),
    }
    match other {
        .Ready => println("ready"),
        .Busy => println("busy"),
    }
}
```
