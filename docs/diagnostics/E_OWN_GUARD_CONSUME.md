# E_OWN_GUARD_CONSUME

A `match` guard consumed a value bound by its pattern.

A guard (`if ...` after a pattern) may be false, and then matching continues
with the next arm. If the guard had already moved the bound value away, that
next arm would see an empty value, so a guard may only read its bindings.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn finish(consume conn: Conn) -> bool { conn.id > 0 }

fn main() {
    let slot: Option<Conn> = .Some(Conn { id: 1 });
    match slot {
        .Some(conn) if finish(conn) => println("finished"),
        .Some(_) => println("kept"),
        .None => println("empty"),
    }
}
```

## How to fix

Test only what the guard needs to read, and consume the value in the arm body.

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) { println(f"close {self.id}"); } }

fn finish(consume conn: Conn) -> bool { conn.id > 0 }

fn main() {
    let slot: Option<Conn> = .Some(Conn { id: 1 });
    match slot {
        .Some(conn) if conn.id > 0 => println(finish(conn)),
        .Some(_) => println("kept"),
        .None => println("empty"),
    }
}
```
