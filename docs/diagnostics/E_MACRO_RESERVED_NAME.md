# E_MACRO_RESERVED_NAME

A macro was given the name of a built-in attribute or macro.

Names such as `test`, `resource`, `include_str` and `embed` belong to the
language. A macro with one of these names would change what they mean.

## Example

```hew,compile_fail
macro test {
    #[()] $f:fn => items { $f }
}

fn main() {}
```

## How to fix

Choose another name.

```hew
macro checked {
    #[()] $f:fn => items { $f }
}

#[checked]
fn answer() -> i64 { 42 }

fn main() {
    println(answer());
}
```
