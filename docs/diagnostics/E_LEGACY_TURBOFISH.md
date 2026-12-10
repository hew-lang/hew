# E_LEGACY_TURBOFISH

A generic call used the removed `::<...>` spelling.

Type arguments are written directly after the name: `Vec<i64>.new()` or
`parse<i64>(text)`.

## Example

```hew,compile_fail
fn main() {
    let items = Vec::<i64>.new();
}
```

## How to fix

Drop the `::`.

```hew
fn main() {
    let items = Vec<i64>.new();
    println(items.len());
}
```
