# E_IMPORT_BINDING_COLLISION

Two imports bind the same name.

Each name in a file refers to one thing. When two imports would bind the same
name, neither is added.

## Example

```hew,compile_fail
import std.fs.{ ReadFile as File };
import std.fs.{ WriteFile as File };

fn main() {}
```

## How to fix

Import each item under its own name, using `as` to rename one, or refer to
items through their module, as in `fs.ReadFile`.

```hew
import std.fs;
import std.fs.{ ReadFile as Reader, WriteFile as Writer };

fn copy_and_close(consume reader: Reader, consume writer: Writer) {
    reader.close();
    writer.close();
}

fn main() {
    match fs.open_read("in.txt") {
        .Ok(reader) => reader.close(),
        .Err(_) => println("cannot open in.txt"),
    }
}
```
