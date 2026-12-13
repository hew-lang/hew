# hew-codec

The one serialization engine behind Hew's `json`, `yaml`, `toml`, `msgpack`
and `cbor` modules. A compiled per-type walk drives a `Sink` with structural
events and pulls from a `Source`; each format only spells those events.
Map and set output is in canonical order, duplicate keys are refused on every
input, and every `DecodeError` carries the path of the failing value.

Ordinary YAML values for `std.encoding.yaml` are available through
`hew_codec::yaml_value::{parse, to_string, Value}`. Their mappings retain
insertion order and report the reserved capacity used by Hew's resource
accounting. Rust consumers moving from `serde_yaml::Value` can convert the
result to `ayaml::Value` with `ayaml::Value::try_from(&value)`.
Tag strings are stored at their exact size on construction. Callers can remove
calls to the previous `managed_tree::normalize_yaml_tags` helper.

The optional `markdown` feature provides `markdown::to_html` and
`markdown::to_html_safe`. Both render through the same parser. The safe
renderer removes authored HTML and checks link and image destinations.

The optional `xml` feature provides `xml::Node` for parsing, navigating and
serializing XML. Each child owns its subtree and remains usable after its
parent is dropped.

`protobuf::Message` stores schema-less Protocol Buffers fields. Setting a
field replaces its previous value. Reading a decoded message selects the
last occurrence of a repeated field number.
