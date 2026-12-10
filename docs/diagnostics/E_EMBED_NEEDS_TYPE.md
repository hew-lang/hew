# E_EMBED_NEEDS_TYPE

`embed!` was used without a type to decode into.

`embed!("file.json")` decodes a data file while compiling, into the type the
context expects. It does not guess a type from the data.

## Example

```hew,compile_fail
fn main() {
    let config = embed!("config.toml");
}
```

## How to fix

Annotate the binding or constant with the type. With `config.json` containing
`{"name": "hew", "port": 8080}` next to the source file:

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
