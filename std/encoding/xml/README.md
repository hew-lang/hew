# std.encoding.xml

XML parsing and serialization for Hew.

## API

| Function                   | Description                                                  |
| -------------------------- | ------------------------------------------------------------ |
| `xml.parse(s)`             | Parse an XML string into a `Node` tree                       |
| `node.to_string()`         | Serialize a node tree back to XML                            |
| `node.get_tag()`           | Get the tag name of an element                               |
| `node.get_attribute(name)` | Get an attribute value (`Option<string>`, `None` if missing) |
| `node.children_count()`    | Number of child nodes                                        |
| `node.get_child(i)`        | Get child node by index (`Option<Node>`, `None` if missing)  |
| `node.get_text()`          | Concatenated text content (recursive)                        |
| `node.is_element()`        | `true` for elements, `false` for text nodes                  |
| `node.close()`             | Release node resources early; otherwise scope exit closes it |

## Example

```hew
import std.encoding.xml;

fn main() {
    let root = xml.parse("<book lang=\"en\"><title>Hew Guide</title></book>").expect("XML parses");
    println(root.get_tag());            // book
    println(root.get_attribute("lang").expect("lang attribute")); // en
    let title = root.get_child(0).expect("title child");
    println(title.get_text());          // Hew Guide
    title.close();
    root.close();
}
```

## Names and escapes

Writing escapes `&`, `<`, `>` and quotes, and writes tab, newline and carriage
return in attribute values and text as character references so they read back
unchanged. Element and attribute names must follow the XML name rules; a name
with a space, a leading digit or markup characters is refused instead of
written.
