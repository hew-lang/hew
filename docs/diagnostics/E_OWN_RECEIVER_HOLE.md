# E_OWN_RECEIVER_HOLE

A `var self` method left a field empty across a step that can fail.

When a `var self` method fails, its caller gets the receiver back as it was. If
the method has moved a field out and then runs a step that can fail, such as a
call, a division or a `?`, a failure there would hand back a receiver with a
missing field.

## Example

```hew,compile_fail
#[resource]
type Conn { fd: i64; }
impl Conn { fn close(consume self) { println(f"close {self.fd}"); } }

type Holder { conn: Conn; count: i64; }

impl Holder {
    fn reset(var self, divisor: i64) {
        let conn = self.conn;
        self.count = 8 / divisor;
        self.conn = conn;
    }
}

fn main() {
    var holder = Holder { conn: Conn { fd: 3 }, count: 0 };
    holder.reset(2);
    println(holder.count);
}
```

## How to fix

Do the failing work before moving the field out, or leave the field in place
and call its methods there. A field of type `Option` can be moved out with
`take()`, which leaves `None` behind.

```hew
#[resource]
type Conn { fd: i64; }
impl Conn { fn close(consume self) { println(f"close {self.fd}"); } }

type Holder { conn: Conn; count: i64; }

impl Holder {
    fn reset(var self, divisor: i64) {
        self.count = 8 / divisor;
    }
}

fn main() {
    var holder = Holder { conn: Conn { fd: 3 }, count: 0 };
    holder.reset(2);
    println(holder.count);
}
```
