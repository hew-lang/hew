# E_OWN_MUTATE_BORROWED

Code tried to change a borrowed value.

A `var` parameter that is not `consume` is the function's private copy of the
caller's value. That works for ordinary data, which can always be copied, but a
value with no copy operation, such as a `Vec` of resources, cannot be copied,
so the function would be changing the caller's value behind its back. Generic
functions meet this when they are instantiated with such a type.

A local binding can also borrow a value. For example, with a
`Vec<dyn Counter>`, `var item = counters[0]` borrows the first box.
You can assign another value to `item`, but calling a method that takes
`var self` would change the original box.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn grow<T>(var items: Vec<T>, consume item: T) -> i64 {
    items.push(item);
    items.len()
}

fn main() {
    let conns: Vec<Conn> = Vec.new();
    println(grow(conns, Conn { id: 1 }));
}
```

## How to fix

Take the value with `consume` so the function owns it, and return it if the
caller still needs it. For a vector, `remove(i)` transfers the element
out. If you need an independent copy of a trait object, use
`dyn (Counter + Clone)` when the implementor supports `Clone`.

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn grow<T>(consume items: Vec<T>, consume item: T) -> Vec<T> {
    var owned = items;
    owned.push(item);
    owned
}

fn main() {
    let conns: Vec<Conn> = Vec.new();
    println(grow(conns, Conn { id: 1 }).len());
}
```
