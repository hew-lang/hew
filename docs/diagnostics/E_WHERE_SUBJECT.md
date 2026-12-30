# E_WHERE_SUBJECT

A `where` clause puts a bound on something other than a type parameter or its associated type.

A bound describes what the caller must supply. In this example the
function always accepts an `i64` as its second argument. A bound on
`i64` tells the compiler nothing about `T`.

## Example

```hew,compile_fail
fn show<T>(value: T, count: i64) where i64: Display {
    println(count);
}

fn main() {}
```

## How to fix

Put the bound on the parameter that needs the operation. For a type
provided by a trait, put it on the associated type, such as `T.Item`.

```hew
fn show<T>(value: T, count: i64) where T: Display {
    println(value);
    println(count);
}

fn main() {
    show("pears", 3);
}
```
