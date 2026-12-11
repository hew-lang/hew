# E_RC_CYCLE

A type can hold a strong `Rc` reference to a value of its own type, which can
form a cycle that is never freed.

`Rc<T>` frees its value when the last strong reference goes away. If a value
can reach itself through strong references, such as a list node whose `next`
eventually points back to it, the count never reaches zero and the memory
leaks. This is reported as a warning.

## Example

```hew,compile_fail
type Node {
    value: i64;
    next: Option<Rc<Node>>;
}

fn main() {
    let node = Node { value: 1, next: .None };
    println(node.value);
}
```

## How to fix

Hold back-references or links that may close a loop with `Weak<T>`, which
does not keep its value alive, or use an index into a collection instead.

```hew
type Node {
    value: i64;
    next: Option<Weak<Node>>;
}

fn main() {
    let node = Node { value: 1, next: .None };
    println(node.value);
}
```
