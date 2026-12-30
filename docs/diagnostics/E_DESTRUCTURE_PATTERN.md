# E_DESTRUCTURE_PATTERN

A match uses a nested tuple or record pattern, or leaves out a record name.

At the top of a match arm, `if let` or `let … else`, a tuple or record
pattern cannot take apart an inner tuple or record in the same step.

## Example

```hew,compile_fail
fn main() {
    let value = (1, (2, 3));
    match value {
        (a, (b, c)) => println(a + b + c),
    }
}
```

## How to fix

Bind the inner value to a name and take it apart in a separate binding.
When matching a record, write its type before the braces. The shorthand
without a type is available in a plain `let` or `for` binding.

```hew
fn main() {
    let value = (1, (2, 3));
    match value {
        (a, pair) => {
            let (b, c) = pair;
            println(a + b + c);
        },
    }
}
```
