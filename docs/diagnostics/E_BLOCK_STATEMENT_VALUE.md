# E_BLOCK_STATEMENT_VALUE

A statement that is a block, an `if` or a `match` produced a value that is
thrown away.

A block-like form (`unsafe { }`, `scope { }`, `select { }`, a plain `{ }`) that
begins a statement ends at its closing `}`. If it produces a value other than
`()`, that value is dropped, which usually means the block was meant as part of
a larger expression on the next line. An `if`, `if let` or `match` statement
drops the value of each branch the same way, often a result that was meant to be
returned.

## Example

```hew,compile_fail
fn main() {
    let x = 1;
    unsafe { x + 1 }
    println(x);
}
```

## How to fix

Bind the value, or write `let _ =` to discard it on purpose. In a branch of an
`if` or `match`, a `;` after the value discards it.

```hew
fn main() {
    let x = 1;
    let y = unsafe { x + 1 };
    println(y);
    if y > 1 {
        count();
    }
}

fn count() -> i64 { 1 }
```
