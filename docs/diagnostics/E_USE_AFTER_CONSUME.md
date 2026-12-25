# E_USE_AFTER_CONSUME

A resource or linear value was used after it had been consumed.

Calling a `consume self` method, such as a resource's `close`, uses the value
up. After that the binding is empty: the value cannot be closed again, read,
or consumed a second time.

An actor keeps its state fields, and a lambda actor its captures, for the next
message. A handler that gives one of them away, or the payload of an enum in
one, must store a replacement before every exit. Otherwise the next message
would find the state empty, and the error points at the place that gives the
value away.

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

In an actor, read the value in place or store a replacement on every path.

```hew
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) { println(f"close {self.id}"); }
}

actor Pool {
    var current: Option<Conn>;

    receive fn id() -> i64 {
        match current { .Some(conn) => conn.id, .None => 0 }
    }

    receive fn renew(id: i64) {
        match current { .Some(conn) => conn.close(), .None => {} }
        current = .Some(Conn { id: id });
    }
}

fn main() {
    let pool = spawn Pool { current: .Some(Conn { id: 1 }) };
    pool.renew(2).expect("renewed");
    println(pool.id().expect("id"));
}
```
