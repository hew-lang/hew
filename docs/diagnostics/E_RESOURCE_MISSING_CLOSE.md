# E_RESOURCE_MISSING_CLOSE

A resource type has no `close` method.

A `#[resource]` type owns something that must be released, such as a file or a
connection. The compiler releases a value that goes out of scope by calling its
`close` method, so every resource type needs one in an inherent `impl`.

## Example

```hew,compile_fail
#[resource]
type Token { id: i64; }

fn main() {
    let t = Token { id: 1 };
}
```

## How to fix

Add `fn close(consume self)` to an `impl` block for the type.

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
