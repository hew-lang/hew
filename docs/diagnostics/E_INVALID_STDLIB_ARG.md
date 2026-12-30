# E_INVALID_STDLIB_ARG

A constant argument violates an unconditionally-trapping standard-library precondition.

Certain standard-library operations enforce domain bounds by panicking rather
than returning a `Result` — for example, Protocol Buffers field numbers in
`std.encoding.protobuf.Message` must lie in `1..=536870911`. When a constant
argument violates such a precondition, the compiler refuses the call at compile
time. A range's `step_by` also needs a positive step. Use `rev` to
iterate in descending order.

## Example

```hew,compile_fail
import std.encoding.protobuf;

fn main() {
    let msg = protobuf.new();
    msg.set_varint(0, 42);
    msg.close();
}
```

## How to fix

Pass a constant within the documented valid range.

```hew
import std.encoding.protobuf;

fn main() {
    let msg = protobuf.new();
    msg.set_varint(1, 42);
    msg.close();
}
```
