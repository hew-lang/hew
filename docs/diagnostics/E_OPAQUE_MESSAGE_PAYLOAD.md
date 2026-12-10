# E_OPAQUE_MESSAGE_PAYLOAD

An opaque handle type was used in an actor message.

Opaque handles, such as an open file, belong to the actor that created them and
cannot be sent to another actor.

## Example

```hew,compile_fail
import std.fs.{ ReadFile };

actor Reader {
    receive fn take(file: ReadFile) {
        file.close();
    }
}

fn main() {}
```

## How to fix

Send what is needed to create the handle, such as a path, and open or create it
inside the receiving actor.

```hew
import std.fs;

actor Reader {
    receive fn take(path: string) {
        match fs.open_read(path) {
            .Ok(file) => file.close(),
            .Err(_) => println(f"cannot open {path}"),
        }
    }
}

fn main() {
    let reader = spawn Reader;
    reader.take("notes.txt").expect("take");
    stop(reader);
    stopped(reader);
}
```
