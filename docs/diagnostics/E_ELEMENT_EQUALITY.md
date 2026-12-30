# E_ELEMENT_EQUALITY

`Vec.contains` cannot compare the vector's elements for equality.

A record can be stored in a vector even when a field such as `bytes`
prevents `contains` from comparing whole records.

## Example

```hew,compile_fail
type Packet { id: i64; data: bytes; }

fn has_packet(packets: Vec<Packet>, needle: Packet) -> bool {
    packets.contains(needle)
}

fn main() {}
```

## How to fix

Choose the fields that define a match and compare them in a loop.
Here a packet's identifier is enough.

```hew
type Packet { id: i64; data: bytes; }

fn has_packet(packets: Vec<Packet>, needle: Packet) -> bool {
    for packet in packets {
        if packet.id == needle.id { return true; }
    }
    false
}

fn main() {}
```
