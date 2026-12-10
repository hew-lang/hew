# E_CLOSURE_CAPTURES_LAMBDA_HANDLE

A closure tried to capture a lambda actor handle.

A lambda actor handle (the value made by `actor |x: T| { ... }`) belongs to the
scope that created it. A closure can be stored and called later, after that
scope is gone, so it cannot capture the handle.

## Example

```hew,compile_fail
fn main() {
    let printer = actor |line: string| { println(line); };
    let log = |line: string| { printer(line); };
    log("hi");
}
```

## How to fix

Call the lambda actor directly from the scope that created it, or spawn a named
actor. A named actor's handle can be captured like any other value.

```hew
actor Printer {
    receive fn print(line: string) {
        println(line);
    }
}

fn main() {
    let printer = spawn Printer;
    let log = |line: string| { printer.print(line).expect("print"); };
    log("hi");
    stop(printer);
    stopped(printer);
}
```
