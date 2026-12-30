# E_SERIAL_KEY_COLLISION

Two fields or variants of a type encode to the same key.

Text formats such as JSON and TOML store each field under a key: the field's
name, its `#[serial(key = "...")]`, or the name after the type's `#[serial(case
= "...")]` rename. Two members with one key could not be told apart when
decoding.

## Example

```hew,compile_fail
import std.encoding.json;

type Stats {
    #[serial(key = "count")]
    packets: i64;
    count: i64;
}

fn main() {
    println(json.encode(Stats { packets: 1, count: 2 }));
}
```

## How to fix

Rename one of the variants or give a field its own key with `#[serial]`.

```hew
import std.encoding.json;

type Stats {
    #[serial(key = "packet_count")]
    packets: i64;
    count: i64;
}

fn main() {
    println(json.encode(Stats { packets: 1, count: 2 }));
}
```
