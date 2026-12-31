### Source changes

#### Standard library API

**JSON, YAML and TOML values.** The three `Value` types are one,
`std.encoding.value`, and the format is an argument. The typed `json.encode`,
`json.decode<T>` and their YAML and TOML counterparts stay where they are.

| Before                                                     | Now                                            |
| ---------------------------------------------------------- | ---------------------------------------------- |
| `import std.encoding.json;`                                | `import std.encoding.value;`                   |
| `json.parse(text)`, `yaml.parse(text)`, `toml.parse(text)` | `value.parse(text, .Json)`, `.Yaml`, `.Toml`   |
| `doc.stringify()`                                          | `doc.stringify(.Json)`, `.Yaml`, `.Toml`       |
| `json.Value`, `yaml.Value`, `toml.Value`                   | `value.Value`                                  |
| `json.object()`, `yaml.object()`, `toml.table()`           | `value.object()`                               |
| `json.array()`, `json.null()`                              | `value.array()`, `value.null()`                |
| `json.from_int(n)`, `from_u64`, `from_string`, `from_bool` | `value.from(n)`                                |
| `json.from_float(x)?`                                      | `value.from(x)`                                |
| `doc.set("port", json.from_int(8080))`                     | `doc.set("port", 8080)`                        |
| `v.get_int()`, `v.get_u64()`, `v.get_float()`              | `v.get<i64>()`, `v.get<u64>()`, `v.get<f64>()` |
| `v.get_string()`, `v.get_bool()`                           | `v.get<string>()`, `v.get<bool>()`             |
| `doc.mapping_keys()`, `doc.keys()`                         | `doc.keys()`, a `Vec<string>`                  |
| `Kind.Mapping`, `Kind.Table`, `Kind.Sequence`              | `Kind.Object`, `Kind.Object`, `Kind.Array`     |

`Kind.Tagged`, `EncodeError.NonFiniteFloat` and
`AccessError.UnsupportedMappingKey` are gone. A local variable named `value`
hides the module, so give it another name.

### Behaviour changes

- `stringify` returns an `EncodeError` for what a format cannot say. JSON now
  refuses NaN and infinity there instead of in `from_float`. A null in a TOML
  document and a date in a JSON or YAML one are refused the same way.
- A YAML document keeps its keys in key order, as JSON and TOML did, not in the
  order they were written. A key that is a number, a bool or null becomes its
  text. A tag, or a key that is a sequence or a mapping, is a `ParseError`.
- `array_get` returns `None` for any index past the end. It returned
  `InvalidIndex` for one above 2147483647.
- An `AccessError`'s text starts with `value:`, not with the format's name.

### Native, ABI and wire changes

- The `hew_json_*`, `hew_yaml_*` and `hew_toml_*` functions that parsed, read
  and built values are `hew_data_*`, and `hew_data_parse` and
  `hew_data_stringify` take the format: 0 for JSON, 1 for YAML, 2 for TOML. The
  exports behind the typed codecs keep their names.
