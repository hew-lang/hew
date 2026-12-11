# E_INVALID_REGEX

A regular-expression literal is not a valid pattern.

`re"..."` literals are compiled when the program is checked, so a mistake in
the pattern, such as an unclosed group, is reported here with the position the
regex parser gave.

## Example

```hew,compile_fail
fn main() {
    match "abc" {
        re"a(b" => println("matched"),
        _ => println("no match"),
    }
}
```

## How to fix

Correct the pattern. Escape characters that have a special meaning, such as
`(`, with a backslash when they should match literally.

```hew
fn main() {
    match "abc" {
        re"a(b)c" => println("matched"),
        _ => println("no match"),
    }
}
```
