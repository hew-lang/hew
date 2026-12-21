# E_BOUNDARY_RESOURCE_MUST_CONSUME

A resource is passed to an `extern` function or bodyless trait method that does
not say whether it takes ownership.

For ordinary functions the compiler reads the body to see what happens to a
`#[resource]` or `#[linear]` argument. An `extern` function or a trait method
without a body has nothing to read, so its parameter must say: `consume` if the
callee takes the value, or leave it a borrow by passing something that can be
borrowed safely.

## Example

```hew,compile_fail
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) {} }

trait Sink {
    fn accept(self, conn: Conn);
}

fn main() {}
```

## How to fix

Mark the parameter `consume` when the callee takes ownership. For a
blocking C function that borrows one opaque resource, use
[`#[blocking_on(conn)]`](E_BLOCKING_ON_SIGNATURE.md).

```hew
#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) {} }

trait Sink {
    fn accept(self, consume conn: Conn);
}

fn main() {}
```
