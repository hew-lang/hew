# E_REGEX_NOT_STRING

A regular-expression pattern was matched against a value that is not a
string.

`re"..."` patterns match text. The value being matched must be a `string`.

## Example

```hew,compile_fail
fn main() {
    match 42 {
        re"4." => println("forties"),
        _ => println("other"),
    }
}
```

## How to fix

Convert the value to a string first, or match it with numeric patterns.

```hew
fn main() {
    let value = 42;
    match f"{value}" {
        re"4." => println("forties"),
        _ => println("other"),
    }
}
```
