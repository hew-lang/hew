# E_TIMESTAMP_FIELDS

Code tried to read or construct the private fields of a timestamp.

A timestamp represents an instant. Its constructors specify the unit
of the offset from the Unix epoch.

## Example

```hew,compile_fail
fn main() {
    let epoch = timestamp { secs: 0 };
}
```

## How to fix

Choose the constructor for the units you have. Use `.unix_parts()` to
read the whole seconds and the remaining nanoseconds.

```hew
fn main() {
    let epoch = timestamp.from_unix_secs(0);
    let (seconds, nanos) = epoch.unix_parts();
    println(seconds);
    println(nanos);
}
```
