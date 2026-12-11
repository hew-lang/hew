# E_CLOSURE_MOVE_REQUIRED

A closure uses a value that cannot be copied, without taking ownership of it.

An ordinary closure captures a copy of each value it uses. A resource, linear
value or other single-owner value has no copy, so the closure must take it
over with `move`, and the original binding cannot be used afterwards.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) {}
}

fn main() {
    let conn = Conn { id: 1 };
    let show = || { println(conn.id); };
    show();
}
```

## How to fix

Write `move` before the closure to transfer the value into it, or copy out
the parts the closure needs.

```hew
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) {}
}

fn main() {
    let conn = Conn { id: 1 };
    let id = conn.id;
    let show = || { println(id); };
    show();
    conn.close();
}
```
