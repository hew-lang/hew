# E_NON_EXHAUSTIVE_MATCH

A `match` does not cover every value its scrutinee can have.

A `match` must handle every case, so that no value can fall through it. The
message names a case that no arm covers, such as a missing enum variant or a
range of integers.

## Example

```hew,compile_fail
enum Light { Red; Amber; Green; }

fn wait_seconds(light: Light) -> i64 {
    match light {
        .Red => 30,
        .Green => 0,
    }
}

fn main() {
    println(wait_seconds(Light.Red));
}
```

## How to fix

Add an arm for each missing case, or a final `_` arm for everything not
already handled.

For an `#[open]` enum from another package, always end the match with
an unguarded `_` arm, even if you listed every known variant. A binding
or a guarded wildcard does not meet this requirement. For an open enum
inside another pattern, cover future cases with a pattern such as
`.Err(_)`.

```hew
enum Light { Red; Amber; Green; }

fn wait_seconds(light: Light) -> i64 {
    match light {
        .Red => 30,
        .Amber => 5,
        .Green => 0,
    }
}

fn main() {
    println(wait_seconds(Light.Amber));
}
```
