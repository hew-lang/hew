# E_EMBED_TYPE

`embed!` was asked to decode into a type that is not plain data.

`embed!` builds a value from a data file, so every part of the type must be
data: numbers, strings, booleans, records, enums, `Option` and collections of
these. Functions, actor handles and resources cannot come from a file.

## Example

```hew,compile_fail
type Config {
    on_start: fn() -> i64;
}

fn main() {
    let config: Config = embed!("config.toml");
}
```

## How to fix

Embed only the data fields into their own type, and build the rest of the value
in code:

```hew,ignore
type Config {
    name: string;
    port: i64;
}

const CONFIG: Config = embed!("config.json");

fn main() {
    println(CONFIG.port);
}
```
