# E_FROM_INVALID

An `impl From<T> for T` converts a type into itself.

Every type already converts into itself, so `?` and other conversions never
look for this impl. Writing it has no effect.

## Example

```hew,compile_fail
enum AppError { Io; }
impl From<AppError> for AppError {
    fn from(value: AppError) -> AppError { value }
}
fn main() {}
```

## How to fix

Remove the impl. Write `From` impls only between different types.

```hew
enum IoError { Closed; }
enum AppError { Io(IoError); }

impl From<IoError> for AppError {
    fn from(value: IoError) -> AppError {
        .Io(value)
    }
}

fn read() -> i64 fails IoError {
    return error .Closed;
}

fn run() -> i64 fails AppError {
    read()?
}

fn main() {
    match run() {
        .Ok(n) => println(n),
        .Err(_) => println("closed"),
    }
}
```
