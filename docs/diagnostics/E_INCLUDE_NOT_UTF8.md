# E_INCLUDE_NOT_UTF8

A file read with `include_str!` is not valid UTF-8 text.

`include_str!` produces a `string`, and strings hold UTF-8 text. Images,
archives and other binary files are not text.

## How to fix

Read binary files with `include_bytes!`, which produces `bytes`:

```hew,ignore
const ICON: bytes = include_bytes!("assets/icon.png");

fn main() {
    println(ICON.len());
}
```

If the file is meant to be text, convert it to UTF-8.
