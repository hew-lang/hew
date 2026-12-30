# E_SERVICE_HANDLER

An actor lacks a matching receive function for a service interface.

Every operation in the interface needs an implementation on the actor.
An ordinary private method cannot receive a service request.

A library can also deliver to an actor that you pass it, as
`std.net.websocket` does. That actor declares the receive functions named
in the message, and they return nothing.

## Example

```hew,compile_fail
interface Reader { receive fn read() -> i64; }

actor Counter: Reader {
    fn read() -> i64 { 1 }
}

fn main() {}
```

## How to fix

Declare a `receive fn` with the same name, parameter types, reply and
`fails` clause as the interface operation.

```hew
interface Reader { receive fn read() -> i64; }

actor Counter: Reader {
    receive fn read() -> i64 { 1 }
}

fn main() {}
```
