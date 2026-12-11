# E_EMBED_KEY

`embed!` would need to run user-defined equality for a map key or set element.

Embedding happens while compiling, and the compiler does not run your methods.
A map or set whose key type has its own `Eq` implementation cannot be checked
for duplicates at compile time.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

impl Eq for Point {
    fn eq(self, other: Point) -> bool { self.x == other.x }
}

fn main() {
    let names: HashMap<Point, string> = embed!("names.json");
}
```

## How to fix

Use a key type with built-in equality, such as `string` or an integer, or
decode the file at run time with `std.encoding.json` or a similar module.
