# E_UNKNOWN_LOOP_LABEL

`break @label` or `continue @label` names a label that no enclosing loop has.

A label is written before a loop as `@name:` and can only be used inside that
loop. Check the spelling and that the loop really encloses the statement.

## Example

```hew,compile_fail
fn main() {
    @outer: for i in 0..3 {
        for j in 0..3 {
            if i + j == 3 { break @outr; }
        }
    }
}
```

## How to fix

Use the name of an enclosing loop's label.

```hew
fn main() {
    @outer: for i in 0..3 {
        for j in 0..3 {
            if i + j == 3 { break @outer; }
        }
    }
}
```
