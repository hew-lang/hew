# E_CHILD_PAREN_ARGS

A supervisor `child` passed its arguments in parentheses.

A child's state fields are named, so they are written in braces like a record
literal: `child worker: Worker { id: 1 }`.

## Example

```hew,compile_fail
actor Worker { let id: i64; receive fn ping() {} }

supervisor Pool {
    child w: Worker(id: 1);
}

fn main() {}
```

## How to fix

Write the arguments in braces.

```hew
actor Worker { let id: i64; receive fn ping() {} }

supervisor Pool {
    child w: Worker { id: 1 };
}

fn main() {}
```
