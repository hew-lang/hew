# E_TYPE_ANNOTATION_NEEDED

A decoding call cannot tell which type to decode into.

`json.decode(text)` and the other codec calls need to know the target type.
Nothing in the call says what it is, so give it.

## Example

```hew,compile_fail
import std.encoding.json;

fn main() {
    let value = json.decode("{\"x\": 1}");
}
```

## How to fix

Name the type on the call, or annotate the binding.

```hew
import std.encoding.json;

type Point { x: i64; }

fn main() {
    let value = json.decode<Point>("{\"x\": 1}").expect("decode");
    println(value.x);
}
```
