# E_EMPTY_KEY_BRACES

An empty `{}` was written where nothing needs to be supplied.

When an actor or record has no fields to set, omit the braces as in
`spawn Worker`. A children set is an exception. Write `{}` for an empty
key template or for a member start such as `spawn farm.workers {}`.

## Example

```hew,compile_fail
actor Worker { receive fn ping() {} }

fn main() {
    let worker = spawn Worker {};
}
```

## How to fix

Remove the empty braces.

```hew
actor Worker { receive fn ping() {} }

fn main() {
    let worker = spawn Worker;
    stop(worker);
    stopped(worker);
}
```
