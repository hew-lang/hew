# E_COLLECTION_ELEMENT

A collection or stream cannot hold the specified element type.

Each function owns its closure environment. A vector can hold functions
directly, but a vector element cannot contain a function inside another
value. A map cannot hold a function directly as its value.

## Example

```hew,compile_fail
type Job { run: fn(i64) -> i64; }

fn main() {
    let jobs: Vec<Job> = Vec.new();
    println(jobs.len());
}
```

## How to fix

Store the functions directly in a vector. For a map, put the function in
a record and use that record as the map value.

For a stream, specify the type of value it yields. For example, use
`Stream<i64>` for integers. A trait name such as `Iterator` or a compiler
type such as `ActorState` cannot stand for the yielded value.

```hew
fn main() {
    let jobs: Vec<fn(i64) -> i64> = Vec.new();
    println(jobs.len());
}
```
