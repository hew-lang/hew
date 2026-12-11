# E_OWN_ELEMENT_RELEASE

A collection operation would release a linear element implicitly.

Assigning a `Vec` or array element releases the element it replaces, clearing
a `Vec` or `HashMap` releases every element, and `HashMap.insert`, `m[k] = v`
and map literals release the value a present key held. A linear value may not
be released that way, so these operations are refused for a linear element
type, in each generic instantiation too. So is any type that stores a linear
value as a `HashMap` key or `HashSet` element.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    var open: HashMap<i64, Tx> = HashMap.new();
    open.insert(1, Tx { id: 1 });
    abandon(open);
}
```

## How to fix

Use the operation that hands the element back: `replace` for a map, and
`pop`, `remove` or `swap` for a `Vec`.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    var open: HashMap<i64, Tx> = HashMap.new();
    if let .Some(old) = open.replace(1, Tx { id: 1 }) {
        old.commit();
    }
    if let .Some(tx) = open.remove(1) {
        tx.commit();
    }
    abandon(open);
}
```
