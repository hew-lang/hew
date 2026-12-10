# E_RESOURCE_CLOSE_MUST_RETURN_UNIT

A resource type's `close` method returns a value.

The compiler calls `close` for you when a resource value goes out of scope
without being consumed, and nothing would receive a returned value. So `close`
returns nothing.

## Example

```hew,compile_fail
#[resource]
type Conn { fd: i64; }

impl Conn {
    fn close(consume self) -> i64 {
        self.fd
    }
}

fn main() {}
```

## How to fix

Return nothing from `close`. If callers need a final value, add a separate
consuming method that returns it.

```hew
#[resource]
type Conn { fd: i64; }

impl Conn {
    fn close(consume self) {
        println(f"closing {self.fd}");
    }

    fn into_fd(consume self) -> i64 {
        let fd = self.fd;
        self.close();
        fd
    }
}

fn main() {
    let c = Conn { fd: 3 };
    println(c.into_fd());
}
```
