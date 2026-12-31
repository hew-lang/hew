# std.encoding.yaml

Typed YAML: `yaml.encode` writes a data value and `yaml.decode<T>` reads one. For
a document whose shape is not known until the program runs, use
[`std.encoding.value`](../value/README.md).

## Typed encode and decode

`yaml.encode(value)` writes any data value as YAML text, and
`yaml.decode<T>(document)` reads it back as `Result<T, wire.DecodeError>`. A
failed decode names the path of the value that did not fit. `yaml.decode(document)`
without a known `T` is `E_TYPE_ANNOTATION_NEEDED`.

```hew
import std.encoding.yaml;

type Config {
    name: string;
    retries: i64;
}

fn main() {
    let document = yaml.encode(Config { name: "api", retries: 3 });
    match yaml.decode<Config>(document) {
        .Ok(config) => println(config.name), // api
        .Err(e) => println(e),
    }
}
```

## Aliases

Anchors and aliases are accepted, but a document whose aliases expand it past
about a million nodes is refused with an `alias expansion limit exceeded`
error before any tree is built. Every document without aliases fits. Input larger than
1 MiB is refused.

See the [stdlib overview](../../README.md) for other modules.
