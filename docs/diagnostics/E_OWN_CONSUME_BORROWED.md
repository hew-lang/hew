# E_OWN_CONSUME_BORROWED

A function tried to give away a value it only borrowed.

An ordinary parameter borrows its argument: the caller still owns it and gets
it back when the call returns. A value without a copy operation, such as a
`#[resource]`, can only be moved out of a binding that owns it, so a function
cannot pass a borrowed parameter, or a field of one, on to a `consume`
parameter or return it.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn finish(consume conn: Conn) { println(f"finish {conn.id}"); }

fn inspect(conn: Conn) {
    finish(conn);
}

fn main() {
    inspect(Conn { id: 1 });
}
```

## How to fix

Declare the parameter `consume` so the function owns the value and may pass it
on, or only read the borrowed value.

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn finish(consume conn: Conn) { println(f"finish {conn.id}"); }

fn inspect(consume conn: Conn) {
    finish(conn);
}

fn main() {
    inspect(Conn { id: 1 });
}
```
