# E_OWN_USE_AFTER_MOVE

A value is used after an earlier step moved it away.

Values that have no copy operation, such as `#[resource]` types, files and
sockets, have exactly one owner. Passing one to a `consume` parameter,
returning it or binding it to another name moves it, and the old name is empty
from then on. Generic code meets this when it is instantiated with such a type:
reading a `T` twice is fine for `i64`, but for a resource the first read
already moved the value.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn keep<T>(consume value: T) -> T {
    let _first = value;
    value
}

fn main() {
    let conn = keep(Conn { id: 1 });
    println(conn.id);
}
```

## How to fix

Use the value once, or keep using the binding that now owns it. If the code
needs the value again afterwards, have the step that took it hand it back.

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn keep<T>(consume value: T) -> T {
    let first = value;
    first
}

fn main() {
    let conn = keep(Conn { id: 1 });
    println(conn.id);
}
```
