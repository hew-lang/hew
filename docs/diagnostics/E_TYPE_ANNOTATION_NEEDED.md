# E_TYPE_ANNOTATION_NEEDED

The compiler cannot work out a type from the code, and needs it written
down.

Hew infers most types from how values are built and used. When nothing pins
a type down, such as an empty collection that is never filled, a generic
call whose type parameter appears only in its result or in a bound that
several impls meet, or a codec call like
`json.decode(text)` that does not say what to decode into, the type has to be
given explicitly.

## Example

```hew,compile_fail
import std.encoding.json;

fn main() {
    let value = json.decode("{\"x\": 1}");
}
```

## How to fix

Name the type on the call, or annotate the binding.

The same applies to other generic calls, such as `Vec.new()` for a vector
that is never filled: write `let items: Vec<i64> = Vec.new();`.

```hew
import std.encoding.json;

type Point { x: i64; }

fn main() {
    let value = json.decode<Point>("{\"x\": 1}").expect("decode");
    println(value.x);
}
```
