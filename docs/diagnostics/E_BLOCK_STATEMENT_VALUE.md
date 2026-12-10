# E_BLOCK_STATEMENT_VALUE

A block at the start of a statement produced a value that is thrown away.

A block-like form (`unsafe { }`, `scope { }`, `select { }`, a plain `{ }`) that
begins a statement ends at its closing `}`. If it produces a value other than
`()`, that value is dropped, which usually means the block was meant as part of
a larger expression on the next line.

## Example

```hew,compile_fail
fn main() {
    let x = 1;
    unsafe { x + 1 }
    println(x);
}
```

## How to fix

Bind the value, or write `let _ =` to discard it on purpose.

```hew
fn main() {
    let x = 1;
    let y = unsafe { x + 1 };
    println(y);
}
```
