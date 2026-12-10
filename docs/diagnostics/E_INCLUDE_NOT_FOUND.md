# E_INCLUDE_NOT_FOUND

A file named by `include_str!`, `include_bytes!` or `embed!` does not exist.

These macros read a file while compiling. The path is relative to the source
file that contains the call, not to the directory you run `hew` from.

## Example

```hew,compile_fail
const SCHEMA: string = include_str!("sql/schema.sql");

fn main() {
    println(SCHEMA);
}
```

## How to fix

Check the path relative to the source file. With `sql/schema.sql` next to the
source file:

```hew,ignore
const SCHEMA: string = include_str!("sql/schema.sql");

fn main() {
    println(SCHEMA.len());
}
```
