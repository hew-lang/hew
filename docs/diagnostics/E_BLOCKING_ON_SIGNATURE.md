# E_BLOCKING_ON_SIGNATURE

A blocking C call must borrow exactly one opaque resource.

The parameter named in `#[blocking_on]` must be a single-owner
`#[opaque] #[resource]` handle. The job copies every other input and its
result. A second handle, a pointer, a single-owner value or a structure
containing one cannot be copied into the job. The function cannot be
variadic, take a `consume` parameter or also use `#[offload]`.

## Example

```hew,compile_fail
extern "C" {
    #[blocking_on(conn)]
    fn query(conn: i64, sql: string) -> i64;
}

fn main() {}
```

## How to fix

Declare a resource with a consuming close method. Borrow it in the query.
If the library can interrupt a query safely from another thread, name a
plain C function that borrows the same handle and returns unit. Otherwise
omit `interrupt: cancel_query`.

```hew
#[opaque]
#[resource]
type Conn {}

extern "C" {
    #[blocking_on(conn, interrupt: cancel_query)]
    fn query(conn: Conn, sql: string) -> i64;
    fn cancel_query(conn: Conn);
    fn disconnect(consume conn: Conn);
}

impl Conn {
    fn close(consume self) {
        unsafe { disconnect(self); }
    }
}

fn main() {}
```
