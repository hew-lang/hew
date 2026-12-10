# E_RESOURCE_CLOSE_MUST_CONSUME

A resource type's `close` method does not take `consume self`.

A `#[resource]` value must be released exactly once. Its `close` method is how
it is released, so `close` takes ownership of the value with `consume self`.
Afterwards the value can no longer be used.

## Example

```hew,compile_fail
#[resource]
type Token { id: i64; }

impl Token {
    fn close(self) {
        println(f"close {self.id}");
    }
}

fn main() {}
```

## How to fix

Declare `close` with `consume self`.

```hew
#[resource]
type Token { id: i64; }

impl Token {
    fn close(consume self) {
        println(f"close {self.id}");
    }
}

fn main() {
    let t = Token { id: 1 };
    println(t.id);
}
```
