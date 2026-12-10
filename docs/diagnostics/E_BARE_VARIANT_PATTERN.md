# E_BARE_VARIANT_PATTERN

A pattern named an enum variant on its own, without `.` or its enum's name.

Variant names live inside their enum. In a pattern, write `.Present` when the
value being matched already has a known enum type, or `Choice.Present` to name
the enum.

## Example

```hew,compile_fail
enum Choice { Present(i64); Absent; }

fn read(value: Choice) -> i64 {
    match value {
        Present(n) => n,
        Absent => 0,
    }
}

fn main() { println(read(Choice.Absent)); }
```

## How to fix

Add the leading dot.

```hew
enum Choice { Present(i64); Absent; }

fn read(value: Choice) -> i64 {
    match value {
        .Present(n) => n,
        .Absent => 0,
    }
}

fn main() { println(read(Choice.Present(3))); }
```
