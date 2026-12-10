# E_ATTRIBUTE_ARGUMENT

An attribute was given arguments it does not accept, or combined with one it
conflicts with.

Each built-in attribute takes a fixed set of arguments: for example
`#[serial(key = "...")]` takes a string key, and `#[test]` and `#[bench]` mark
different kinds of entry point, so one function cannot be both.

## Example

```hew,compile_fail
#[test]
#[bench]
fn sample() {}

fn main() {}
```

## How to fix

Check the attribute's documented form and remove or correct the argument. Here,
keep one of the two markers.

```hew
#[test]
fn sample() {}

fn main() {}
```
