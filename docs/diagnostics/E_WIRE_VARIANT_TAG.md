# E_WIRE_VARIANT_TAG

An enum variant has a numeric tag outside a wire schema.

A tag such as `@1` gives a variant a stable identity when it travels
over the wire. An ordinary enum has no wire schema for that tag.

## Example

```hew,compile_fail
enum State {
    Idle @1;
    Busy @2;
}

fn main() {}
```

## How to fix

Mark the enum with `#[wire]` to keep the tags. If the enum is local,
remove the tags instead.

```hew
#[wire]
enum State {
    Idle @1;
    Busy @2;
}

fn main() {}
```
