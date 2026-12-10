# E_BLOCK_STATEMENT_OPERAND

A block at the start of a statement was used as the left side of an operator.

A `{ ... }` block that begins a statement is a complete statement: it ends at
its closing `}`. Whatever follows, such as `+ 1`, starts something new, so the
block cannot be an operand.

## Example

```hew,compile_fail
fn main() {
    let x = 1;
    { x } + 1;
}
```

## How to fix

Bind the block's value first, or wrap the block in parentheses.

```hew
fn main() {
    let x = 1;
    let y = ({ x }) + 1;
    println(y);
}
```
