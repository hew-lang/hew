# E_USE_AFTER_CONSUME

A resource or linear value was used after it had been consumed.

Calling a `consume self` method, such as a resource's `close`, uses the value
up. After that the binding is empty: the value cannot be closed again, read,
or consumed a second time.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) { println(f"close {self.id}"); }
}

fn main() {
    let conn = Conn { id: 1 };
    conn.close();
    conn.close();
}
```

## How to fix

Consume the value once, and finish every other use of it before that point.

```hew
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) { println(f"close {self.id}"); }
}

fn main() {
    let conn = Conn { id: 1 };
    println(conn.id);
    conn.close();
}
```
