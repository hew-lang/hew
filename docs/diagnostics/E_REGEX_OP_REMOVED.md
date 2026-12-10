# E_REGEX_OP_REMOVED

A regular expression was matched with a removed operator such as `=~`.

Match text against a pattern with a `match` arm or `Pattern.is_match()`.

## Example

```hew,compile_fail
fn main() {
    let ok = "abc" =~ re"a.c";
}
```

## How to fix

Call `is_match` on the pattern.

```hew
fn main() {
    let ok = re"a.c".is_match("abc");
    println(ok);
}
```
