# E_PATH_MEMBER_NOT_FOUND

The expected enum or machine has no variant with this name.

A `.Variant` shorthand is looked up in the type the context expects. This is
often a misspelling or a variant that was renamed.

## Example

```hew,compile_fail
enum Status {
    Ready;
    Busy;
}

fn main() {
    let state: Status = .Idle;
}
```

## How to fix

Use a variant that the type declares.

```hew
enum Status {
    Ready;
    Busy;
}

fn main() {
    let state: Status = .Ready;
    println(state == .Ready);
}
```
