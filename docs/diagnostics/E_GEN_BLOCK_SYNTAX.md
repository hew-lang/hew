# E_GEN_BLOCK_SYNTAX

`gen` was not followed by a block.

A generator expression is `gen { ... }`: the block's `yield` statements produce
the generator's values.

## Example

```hew,compile_fail
fn main() {
    let numbers = gen 1;
}
```

## How to fix

Put the generator's body in braces and `yield` each value.

```hew
fn main() {
    let numbers = gen { yield 1; yield 2; };
    for n in numbers { println(n); }
}
```
