# E_EXTERN_OWNERSHIP

An `extern` declaration disagrees with what a Hew runtime symbol does with
ownership.

The runtime records, for each symbol it exports, whether it takes a parameter
over or only borrows it, and whether its result is the caller's to release. A
call through a declaration that says otherwise would leak the value or release
it twice, so it is refused at the declaration.

## Example

`hew_proto_msg_free` releases the deque it is given:

```hew,compile_fail
#[opaque]
type Handle {}

extern "C" {
    fn hew_proto_msg_new() -> Handle;
    fn hew_proto_msg_free(handle: Handle);
}

fn main() {
    let handle = unsafe { hew_proto_msg_new() };
    unsafe { hew_proto_msg_free(handle) };
}
```

## How to fix

Spell the parameter as the diagnostic suggests. A parameter the runtime takes
over is `consume`; one it only borrows is not.

```hew,no_run
#[opaque]
type Handle {}

extern "C" {
    fn hew_proto_msg_new() -> Handle;
    fn hew_proto_msg_free(consume handle: Handle);
}

fn main() {
    let handle = unsafe { hew_proto_msg_new() };
    unsafe { hew_proto_msg_free(handle) };
}
```

A result the runtime does not hand over, or one that borrows runtime memory,
has no `extern` spelling: use the standard library function that wraps the
symbol.
