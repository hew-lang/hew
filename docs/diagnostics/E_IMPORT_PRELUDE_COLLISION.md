# E_IMPORT_PRELUDE_COLLISION

An import binds a name from the prelude.

Names such as `Option`, `Result`, `Vec` and `println` are always in scope and
cannot be replaced by an import.

## Example

```hew,compile_fail
import std.fs.{ ReadFile as Result };

fn main() {}
```

## How to fix

Import the item under another name with `as`, or refer to it through its
module.

```hew
import std.fs.{ ReadFile as FileReader };
import std.fs;

fn open(path: string) -> Result<FileReader, fs.IoError> {
    fs.open_read(path)
}

fn main() {
    match open("notes.txt") {
        .Ok(file) => file.close(),
        .Err(_) => println("cannot open notes.txt"),
    }
}
```
