# E_OPTIONAL_CHAIN_MUTATES

A method that changes its receiver was called through `?.`.

`value?.member` reads through an `Option` without unwrapping it. It works on a
copy of the payload, so a method that changes its receiver would change nothing
that you could see afterwards.

## Example

```hew,compile_fail
fn main() {
    var items: Option<Vec<i64>> = .Some([1, 2]);
    items?.push(3);
}
```

## How to fix

Unwrap the value with `if let` or `match`, change it, and store it back.

```hew
fn main() {
    var items: Option<Vec<i64>> = .Some([1, 2]);
    if let .Some(list) = items {
        var grown = list;
        grown.push(3);
        items = .Some(grown);
    }
    let count = items?.len() ?? 0;
    println(count);
}
```
