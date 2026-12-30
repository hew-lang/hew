# E_DELIVERY_ARGUMENTS

A delivery view has the wrong argument list.

The first argument of `mailbox` or `policy` is the target. The remaining
arguments need names so the compiler can tell which option each value sets.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    let _ = mailbox(bell, .Reject).ring();
}
```

## How to fix

Write the target first, then name the option. For a one-shot timer use
`mailbox(self, after: 1s)` inside the actor and name any `overdue` or
`on_full` option as well.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    let _ = mailbox(bell, on_full: .Reject).ring();
}
```
