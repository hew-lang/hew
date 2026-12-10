# E_OWN_MUTATE_BORROWED

Code changed a value through a parameter that only borrows it.

A `var` parameter that is not `consume` is the function's private copy of the
caller's value. That works for ordinary data, which can always be copied, but a
value with no copy operation, such as a `Vec` of resources, cannot be copied,
so the function would be changing the caller's value behind its back. Generic
functions meet this when they are instantiated with such a type.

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
caller still needs it.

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
