### Source changes

#### Standard library API

**`std.encoding.xml`, `std.encoding.csv` and `std.encoding.protobuf` replace
sentinel returns with `Option` and `bool`.** Missing attributes, cells, headers,
child nodes and string fields now return `.None` instead of `""` or a null
`Node`, so an explicitly empty value (`.Some("")`) is distinguishable from
absence. `xml.Node.is_element()` now returns `bool` instead of a tri-state
`i32`.

| Before                                   | After                                            |
| ---------------------------------------- | ------------------------------------------------ |
| `node.get_attribute(name) -> string`     | `node.get_attribute(name) -> Option<string>`     |
| `node.get_child(index) -> Node`          | `node.get_child(index) -> Option<Node>`          |
| `node.is_element() -> i32`               | `node.is_element() -> bool`                      |
| `table.header(col) -> string`            | `table.header(col) -> Option<string>`            |
| `table.get(row, col) -> string`          | `table.get(row, col) -> Option<string>`          |
| `table.get_by_name(row, name) -> string` | `table.get_by_name(row, name) -> Option<string>` |
| `msg.get_string(field) -> string`        | `msg.get_string(field) -> Option<string>`        |

`node.get_child(index)` now returns `.None` for negative indices and indices
above `i32::MAX` instead of panicking.

```hew,ignore
// Before
let id = node.get_attribute("id");
let child = node.get_child(0);
if child.is_element() == 1 {
    println(id);
}
let cell = table.get_by_name(0, "name");
let text = msg.get_string(2);

// After
let id = node.get_attribute("id").expect("id attribute");
let child = node.get_child(0).expect("child node");
if child.is_element() {
    println(id);
}
let cell = table.get_by_name(0, "name").expect("name cell");
let text = msg.get_string(2).expect("string field");
```
