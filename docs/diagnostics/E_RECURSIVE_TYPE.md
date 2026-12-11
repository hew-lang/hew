# E_RECURSIVE_TYPE

A type contains itself by value, so it would have no finite size.

A record or enum stores its fields inline. A `Node` with a field of type
`Option<Node>` would need room for another `Node`, which needs room for
another, without end.

## Example

```hew,compile_fail
type Node {
    value: i64;
    next: Option<Node>;
}

fn main() {}
```

## How to fix

Store the recursive part behind a reference type such as `Rc<T>`, or declare
an enum `indirect` so its variants are stored out of line.

```hew
indirect enum List {
    Cons(i64, List);
    Empty;
}

fn total(list: List) -> i64 {
    match list {
        .Cons(head, tail) => head + total(tail),
        .Empty => 0,
    }
}

fn main() {
    let list = List.Cons(1, List.Cons(2, List.Empty));
    println(total(list));
}
```
