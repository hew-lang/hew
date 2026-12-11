# E_REFUTABLE_FOR

A `for` loop binds its elements with a pattern that can fail to match.

A `for` loop binds every element it visits, so its pattern must match all of
them. A pattern that names an enum variant or a literal can fail. A plain
`let` with such a pattern reports `E_REFUTABLE_LET` instead.

## Example

```hew,compile_fail
fn main() {
    let values = [Option.Some(1), Option.None];
    for .Some(n) in values {
        println(n);
    }
}
```

## How to fix

Bind the whole element, then pick out the cases you want inside the loop.

```hew
fn main() {
    let values = [Option.Some(1), Option.None];
    for value in values {
        if let .Some(n) = value {
            println(n);
        }
    }
}
```
