# E_CONFINED_AUTHORITY

A `#[confined]` function or actor acquires access to the outside world.

`#[confined]` code may use only the resources and services it is given. It
cannot open files by path, use standard input or output directly, look up host
services, or call user `extern` functions, even through helpers.

## How to fix

Open the resource outside and pass it in, for example as an actor field or a
parameter.

```hew,ignore
import std.fs;

#[confined]
actor Reader {
    let source: fs.ReadFile;
    receive fn read() -> Result<bytes, fs.IoError> {
        source.read()
    }
}
```
