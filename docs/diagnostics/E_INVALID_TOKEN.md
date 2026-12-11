# E_INVALID_TOKEN

The source contains text that is not part of the language.

A character that Hew does not use outside strings and comments, or a block
comment that is never closed, cannot be read at all.

## Example

```hew,compile_fail
fn main() {
    let total = 1 § 2;
}
```

## How to fix

Remove or replace the character, or close the comment with `*/`. Characters
that look like ASCII punctuation but are not, often pasted from documents, are
a common cause.

```hew
fn main() {
    let total = 1 + 2;
    println(total);
}
```
