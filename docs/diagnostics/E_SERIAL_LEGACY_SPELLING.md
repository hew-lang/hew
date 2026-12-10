# E_SERIAL_LEGACY_SPELLING

A type or field used a retired serialization attribute.

Naming for JSON, TOML and other text formats is set in one place:
`#[serial(case = "...")]` on the type and `#[serial(key = "...")]` on a field.
Format-specific attributes such as `#[json(...)]` were retired.

## Example

```hew,compile_fail
#[json(camelCase)]
type Reading { sensor_id: i64; }

fn main() {}
```

## How to fix

Use `#[serial]`.

```hew
#[serial(case = "camelCase")]
type Reading { sensor_id: i64; }

fn main() {}
```
