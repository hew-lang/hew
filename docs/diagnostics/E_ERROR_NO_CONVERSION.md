# E_ERROR_NO_CONVERSION

`?` cannot convert the callee's error type into the caller's.

`?` returns early with the callee's error. When the function's own `fails` type
differs, `?` converts the error with an `impl From<CalleeError> for
CallerError`. Without that impl, there is no conversion.

## Example

```hew,compile_fail
enum ParseError { Empty; }
enum AppError { Io; }

fn parse(text: string) -> i64 fails ParseError {
    if text.is_empty() { return error .Empty; }
    1
}

fn run() -> i64 fails AppError {
    parse("")?
}

fn main() {}
```

## How to fix

Add a `From` impl, often wrapping the callee's error in a variant of the
caller's, or handle the error with `match` before returning.

```hew
enum ParseError { Empty; }
enum AppError { Io; Parse(ParseError); }

impl From<ParseError> for AppError {
    fn from(value: ParseError) -> AppError {
        .Parse(value)
    }
}

fn parse(text: string) -> i64 fails ParseError {
    if text.is_empty() { return error .Empty; }
    1
}

fn run() -> i64 fails AppError {
    parse("")?
}

fn main() {
    match run() {
        .Ok(n) => println(n),
        .Err(_) => println("failed"),
    }
}
```
