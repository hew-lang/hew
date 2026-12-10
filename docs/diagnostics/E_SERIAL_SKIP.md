# E_SERIAL_SKIP

A field marked `#[serial(skip)]` is not an `Option`.

A skipped field is left out when encoding, so decoding has no value for it and
sets it to `None`. The field must be an `Option` so that `None` is a valid
value.

## Example

```hew,compile_fail
import std.encoding.json;

type Session {
    user: string;
    #[serial(skip)]
    token: string;
}

fn main() {
    println(json.encode(Session { user: "ada", token: "secret" }));
}
```

## How to fix

Make the field an `Option`.

```hew
import std.encoding.json;

type Session {
    user: string;
    #[serial(skip)]
    token: Option<string>;
}

fn main() {
    println(json.encode(Session { user: "ada", token: .Some("secret") }));
}
```
