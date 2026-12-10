# E_STRING_INDEX_ASSIGN

A string was changed by assigning to an index or range.

Strings are immutable UTF-8 text. A character can take more than one byte, so
replacing one in place could change the length of the string.

## Example

```hew,compile_fail
fn main() {
    var name = "hew";
    name[0] = "H";
}
```

## How to fix

Build a new string from the parts you want.

```hew
fn main() {
    let name = "hew";
    let capitalized = "H" + name[1..];
    println(capitalized);
}
```
