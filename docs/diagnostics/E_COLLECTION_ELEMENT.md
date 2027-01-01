# E_COLLECTION_ELEMENT

A collection or stream cannot hold the specified element type.

Each function owns its closure environment. A vector holds functions, and
values that contain them, but a map cannot hold a function directly as its
value.

## Example

```hew,compile_fail
fn main() {
    let jobs: HashMap<string, fn(i64) -> i64> = HashMap.new();
    println(jobs.len());
}
```

## How to fix

Put the function in a record and use that record as the map value.

For a stream, specify the type of value it yields. For example, use
`Stream<i64>` for integers. A trait name such as `Iterator` or a compiler
type such as `ActorState` cannot stand for the yielded value.

```hew
type Job { run: fn(i64) -> i64; }

fn main() {
    let jobs: HashMap<string, Job> = HashMap.new();
    println(jobs.len());
}
```
