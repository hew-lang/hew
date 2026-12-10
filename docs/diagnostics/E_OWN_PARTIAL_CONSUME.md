# E_OWN_PARTIAL_CONSUME

A field with no copy operation was moved out of a value that still needs it.

A `#[resource]` type with its own `close` must stay whole until it is closed,
so one of its fields cannot be moved out on its own: the rest of the value
would be left with a hole that `close` cannot handle.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

#[resource]
type Session { conn: Conn; user: string; }
impl Session { fn close(consume self) { println(f"end {self.user}"); } }

fn detach(consume session: Session) -> Conn {
    session.conn
}

fn main() {
    let conn = detach(Session { conn: Conn { id: 1 }, user: "ada" });
    println(conn.id);
}
```

## How to fix

Give the type a method that takes the whole value apart, or hold the field in
an `Option` and `take()` it. If the outer type needs no cleanup of its own,
drop `#[resource]` from it so it can be destructured freely.

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

type Session { conn: Conn; user: string; }

fn detach(consume session: Session) -> Conn {
    session.conn
}

fn main() {
    let conn = detach(Session { conn: Conn { id: 1 }, user: "ada" });
    println(conn.id);
}
```
