# E_LOCAL_CONDITIONAL_INIT

A local declared without a value is assigned on only some paths before it is
used.

`let name: T;` declares a local whose value comes later. Every path that
reaches a use must assign it first. Here, the `if` has no `else`, so the local
is still empty when the condition is false.

## Example

```hew,compile_fail
fn main() {
    let label: string;
    if true {
        label = "yes";
    }
    println(label);
}
```

## How to fix

Assign the local in every branch, or give it a value where it is declared. An
`if` expression often reads better: `let label = if ready { "yes" } else { "no"
};`.

```hew
fn main() {
    let ready = true;
    let label: string;
    if ready {
        label = "yes";
    } else {
        label = "no";
    }
    println(label);
}
```
