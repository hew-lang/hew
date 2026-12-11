# E_UNEXPECTED_EOF

The file ended while a construct was still open.

A block, list, call or expression was started but not finished before the end
of the file. This is most often a missing `}` or `)`, possibly far above the
end of the file where the construct began.

## Example

```hew,compile_fail
fn main() {
    println(1);
```

## How to fix

Close every open brace, bracket and parenthesis. An editor that highlights
matching brackets helps find the one that is missing.

```hew
fn main() {
    println(1);
}
```
