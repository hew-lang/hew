# E_RESERVED_TYPE_NAME

A type was declared with a name the language reserves.

Built-in type names, such as `i64`, `string` and `bool`, cannot be reused for
declarations.

## Example

```hew,compile_fail
type string {
    bytes: Vec<u8>;
}

fn main() {}
```

## How to fix

Choose another name.

```hew
type Text {
    bytes: Vec<u8>;
}

fn main() {
    let t = Text { bytes: [104, 105] };
    println(t.bytes.len());
}
```
