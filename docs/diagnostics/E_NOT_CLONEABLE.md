# E_NOT_CLONEABLE

`.clone()` was called on a type that has no clone operation.

A record or enum can be cloned when every field can. Functions and closures,
resources, opaque handles and other values with a single owner cannot be
copied, so neither can a type that contains one. The message names the field
that prevents the clone.

## Example

```hew,compile_fail
type Job {
    id: i64;
    work: fn(i64) -> i64;
}

fn main() {
    let job = Job { id: 1, work: |x: i64| -> i64 { x * 2 } };
    let copy = job.clone();
    println(copy.id);
}
```

## How to fix

For a plain trait object such as `dyn Counter`, borrow it for reads or move
it to its next owner. To keep both owners, declare the object as
`dyn (Counter + Clone)` when boxing the concrete value. The concrete type
must support `Clone`. Copies share the value until a mutable or consuming
method needs its own copy.

Clone only the parts that can be copied, or build a new value instead of
cloning the old one.

```hew
type Job {
    id: i64;
    work: fn(i64) -> i64;
}

fn main() {
    let job = Job { id: 1, work: |x: i64| -> i64 { x * 2 } };
    let id = job.id;
    println(id);
}
```
