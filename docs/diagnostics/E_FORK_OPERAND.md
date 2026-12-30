# E_FORK_OPERAND

A `fork` operand must be a call, a batch of calls or a block.

A call after `fork` runs in a child task. A bare value or arithmetic
expression does not say what work belongs to the child.

## Example

```hew,compile_fail
fn main() {
    let answer = scope {
        let task = fork 42;
        await task
    };
    println(answer);
}
```

## How to fix

Put the work inside a block.

```hew
fn main() {
    let answer = scope {
        let task = fork { 40 + 2 };
        await task
    };
    println(answer);
}
```
