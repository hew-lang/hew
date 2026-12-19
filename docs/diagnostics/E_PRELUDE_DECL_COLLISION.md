# E_PRELUDE_DECL_COLLISION

A declaration reuses a name from the prelude.

The prelude protects names such as `Option`, `Result`, `MetaKey`,
`TraceContext`, `TraceId` and `SpanId`.
Redeclaring one would make code mean different things in different files.

## Example

```hew,compile_fail
enum Option<T> {
    Yes(T);
    No;
}

fn main() {}
```

## How to fix

Choose another name.

```hew
enum Answer<T> {
    Yes(T);
    No;
}

fn main() {
    let a: Answer<i64> = .Yes(1);
    match a {
        .Yes(n) => println(n),
        .No => println("no"),
    }
}
```
