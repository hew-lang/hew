# E_MAIN_SIGNATURE

`main` takes parameters or returns something other than `()`, an integer or `Result<(), E>`.

The program's entry function is called by the runtime with no arguments.
Its return value becomes the process exit status: `()` exits with 0, an
integer is the status itself, and `Result<(), E>` exits with 0 on `Ok` and
reports the error on `Err`. Command-line arguments are read with
`os.args()` from `std.os`.

## Example

```hew,compile_fail
fn main() -> string {
    "done"
}
```

## How to fix

Print the value, or return an exit status.

```hew
fn main() -> i64 {
    println("done");
    0
}
```
