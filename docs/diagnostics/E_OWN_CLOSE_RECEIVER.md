# E_OWN_CLOSE_RECEIVER

A resource's `close` method can finish without releasing the resource.

`close(consume self)` is the one place a resource is released. Every path
through it must consume `self`, usually by passing it to the function that
frees it. A path that returns early or skips the release would leak the
resource.

## Example

```hew,compile_fail
extern "C" {
    fn hew_proto_msg_new() -> Handle;
    fn hew_proto_msg_free(consume handle: Handle);
}

#[resource]
#[opaque]
type Handle {}

impl Handle {
    fn close(consume self) {
        let count = 3;
        if count > 2 {
            unsafe { hew_proto_msg_free(self) };
        }
    }
}

fn main() {
    let _handle = unsafe { hew_proto_msg_new() };
}
```

## How to fix

Release `self` on every path through `close`.

```hew,no_run
extern "C" {
    fn hew_proto_msg_new() -> Handle;
    fn hew_proto_msg_free(consume handle: Handle);
}

#[resource]
#[opaque]
type Handle {}

impl Handle {
    fn close(consume self) {
        unsafe { hew_proto_msg_free(self) };
    }
}

fn main() {
    let _handle = unsafe { hew_proto_msg_new() };
}
```
