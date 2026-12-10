# E_OPAQUE_CONSTRUCT

An opaque handle type was built with a record literal.

Opaque types, such as `std.fs.ReadFile`, wrap something the runtime owns: an
open file, a socket, a timer. Only the functions of the module that declares
the type can create one.

## Example

```hew,compile_fail
import std.fs.{ ReadFile };

fn main() {
    let file = ReadFile {};
}
```

## How to fix

Get the value from the function that creates it, such as `fs.open_read`.

```hew
import std.fs;

fn main() {
    match fs.open_read("notes.txt") {
        .Ok(file) => file.close(),
        .Err(_) => println("cannot open notes.txt"),
    }
}
```
