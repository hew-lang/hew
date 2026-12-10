# E_FORMAT_CANNOT_REPRESENT

A value cannot be written in the chosen data format.

Some formats cannot hold every value. A TOML document is a table, so its root
must be a record or a map with `string` keys, and TOML has no null, so an
`Option` field must be marked `optional` in a `#[wire]` record.

## Example

```hew,compile_fail
import std.encoding.toml;

fn main() {
    println(toml.encode([1, 2, 3]));
}
```

## How to fix

Wrap the value in a record, or use a format that can represent it, such as
JSON.

```hew
import std.encoding.toml;

type Settings {
    ports: Vec<i64>;
}

fn main() {
    println(toml.encode(Settings { ports: [1, 2, 3] }));
}
```
