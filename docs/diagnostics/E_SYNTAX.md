# E_SYNTAX

The source does not follow Hew's grammar.

The parser could not read this part of the file. The message says what it
found and, where it can, what Hew writes instead; many of these errors point
out spellings from other languages, such as `let mut` or `function`, or
syntax that Hew has removed.

## Example

```hew,compile_fail
fn main() {
    let mut total = 1;
    println(total);
}
```

## How to fix

Follow the message. Here, Hew spells a mutable binding `var`.

```hew
fn main() {
    var total = 1;
    total = total + 1;
    println(total);
}
```
