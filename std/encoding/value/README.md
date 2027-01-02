# std.encoding.value

One data value for JSON, YAML and TOML documents whose shape is not known until
the program runs. `parse(text, format)` reads a document and
`stringify(format)` writes one, so a program can pick the format while it runs
and move data from one format to another. When the shape is known, prefer the
typed `encode` and `decode` of [`std.encoding.json`](../json/README.md),
[`std.encoding.yaml`](../yaml/README.md) and
[`std.encoding.toml`](../toml/README.md).

```hew
import std.encoding.value;

fn format_for(path: string) -> value.Format {
    if path.ends_with(".toml") {
        .Toml
    } else if path.ends_with(".json") {
        .Json
    } else {
        .Yaml
    }
}

fn main() {
    let text = "[server]\nname = \"api\"\nport = 8000\n";
    let doc = value.parse(text, format_for("service.toml")).expect("valid document");
    var server = doc.get_field("server").expect("an object").expect("server is present");
    server.set("port", 9000).expect("an object");
    println(server.stringify(.Json).expect("JSON can hold it")); // {"name":"api","port":9000}

    // `doc` still holds its own copy.
    println(doc.stringify(.Json).expect("JSON can hold it")); // {"server":{"name":"api","port":8000}}
}
```

Values own their data and clean up automatically. Assigning a value, or taking a
field or an element, gives an independent one.

## Reading

`type_of()` returns a `Kind`: `Null`, `Bool`, `Integer`, `Float`, `String`,
`Array`, `Object` or `Datetime`.

`get<T>()` reads a `bool`, `i64`, `u64`, `f64` or `string`, and `get_datetime()`
reads a TOML date or time as text. Both return an `AccessError` instead of
inventing a zero or an empty string: `WrongKind(expected, actual)` for another
kind, and `IntegerRange` for an integer that the type cannot hold. An integer is
not read as a float.

`get_field(key)` and `array_get(index)` return
`Result<Option<Value>, AccessError>`:

- A missing key or element is `Ok(None)`.
- An explicit null is `Ok(Some(value))` whose kind is `Null`.
- A receiver of the wrong kind is `WrongKind(expected, actual)`.
- A negative index is `InvalidIndex`.

`keys()` returns an object's keys as a `Vec<string>`, in key order.
`array_len()` counts an array's elements.

## Building

`object()`, `array()` and `null()` make values, and `from(source)` makes one from
a `bool`, `i64`, `u64`, `f64` or `string`. `set(key, child)` and `push(child)`
change a `var` value and take the same types directly:

```hew
import std.encoding.value;

fn main() {
    var ports = value.array();
    ports.push(80).expect("an array");
    ports.push(443).expect("an array");
    var doc = value.object();
    doc.set("name", "api").expect("an object");
    doc.set("ports", ports).expect("an object");
    println(doc.stringify(.Json).expect("JSON can hold it")); // {"name":"api","ports":[80,443]}
}
```

A failed call changes neither the receiver nor the child.

Implement `ToValue` to store a type of your own with `from`, `set` and `push`,
and `FromValue` to read one with `get`:

```hew
import std.encoding.value.{self, AccessError, FromValue, ToValue, Value};

type Port {
    number: i64;
}

impl ToValue for Port {
    fn to_value(self) -> Value {
        value.from(self.number)
    }
}

impl FromValue for Port {
    fn from_value(source: Value) -> Port fails AccessError {
        Port { number: source.get<i64>()? }
    }
}

fn main() {
    var doc = value.object();
    doc.set("port", Port { number: 8080 }).expect("an object");
    let port = doc.get_field("port").expect("an object").expect("port is present");
    println(port.get<Port>().expect("a port").number); // 8080
}
```

## What each format can hold

A value holds what the three formats share, and `stringify` returns an
`EncodeError` when the format cannot say something:

| Value                          | JSON    | YAML    | TOML    |
| ------------------------------ | ------- | ------- | ------- |
| Null                           | yes     | yes     | refused |
| Date or time                   | refused | refused | yes     |
| NaN and infinity               | refused | yes     | yes     |
| Integer above `i64`'s range    | yes     | yes     | refused |
| Document that is not an object | yes     | yes     | refused |

Objects have string keys and keep them in key order. The last of several equal
JSON keys wins; YAML and TOML refuse a repeated key. A YAML key that is a number,
a bool or null becomes its text, and a YAML tag, or a key that is a sequence or a
mapping, is a `ParseError`. Comments and layout are not kept.

A YAML document larger than 1 MiB, or one whose aliases expand it past about a
million nodes, is refused before any value is built, and writing YAML larger
than 1 MiB is refused.

Equality compares what values hold. An integer and a float are different values,
and positive and negative zero are equal. `Hash` is not available.

See the [stdlib overview](../../README.md) for other modules.
