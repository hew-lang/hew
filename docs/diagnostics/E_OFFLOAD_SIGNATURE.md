# E_OFFLOAD_SIGNATURE

An `#[offload]` extern function takes or returns a value that cannot be handed
to a background job.

An `#[offload]` C function runs on a blocking pool while the calling task
waits, and the job keeps its own copy of every argument and its result until it
finishes, even if the caller is cancelled. Values with a single owner,
`#[opaque]` handles and pointers cannot be copied that way.

## Example

```hew,compile_fail
#[opaque]
type Conn {}

extern "C" {
    #[offload]
    fn db_query(conn: Conn, sql: string) -> string;
}

fn main() {}
```

## How to fix

Pass plain values, such as strings, numbers and bytes, and keep handles on the
calling side. For a call that needs one opaque resource, use
[`#[blocking_on(conn)]`](E_BLOCKING_ON_SIGNATURE.md).

```hew
extern "C" {
    #[offload]
    fn db_query(database: string, sql: string) -> string;
}

fn main() {}
```
