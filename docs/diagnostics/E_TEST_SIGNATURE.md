# E_TEST_SIGNATURE

A `#[test]` function has a shape the test runner cannot call.

`hew test` calls each test with no arguments. A test cannot have type
parameters, because nothing would choose them, and cannot be a generator.

## Example

```hew,ignore
#[test]
fn round_trip<T>() {}

fn main() {}
```

## How to fix

Write the test as a plain function. To test a generic function, call it with
concrete types from the test.

```hew
#[test]
fn round_trip() {
    assert(1 + 1 == 2);
}

fn main() {}
```
