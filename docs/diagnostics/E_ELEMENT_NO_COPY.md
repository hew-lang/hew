# E_ELEMENT_NO_COPY

An element was copied out of a collection whose element type cannot be copied.

`append` copies each element of its argument. A resource type has exactly
one owner, so it has no copy. A plain trait object also has one owner.
For `Vec<dyn Counter>`, use `get` or a plain `for` loop to borrow an
element. For a copying snapshot such as `.iter()`, use
`Vec<dyn (Counter + Clone)>` and supply cloneable values.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) {} }

fn main() {
    var conns: Vec<Conn> = Vec.new();
    conns.push(Conn { id: 1 });
    let first = conns.get(0);
}
```

## How to fix

Move the element out with an owning operation such as `pop()` or `remove(i)`,
or iterate the collection by value.

```hew
#[resource]
type Conn { id: i64; }

impl Conn {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}

fn main() {
    var conns: Vec<Conn> = Vec.new();
    conns.push(Conn { id: 1 });
    let conn = conns.pop();
    conn.close();
}
```
