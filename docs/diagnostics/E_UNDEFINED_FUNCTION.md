# E_UNDEFINED_FUNCTION

A call names a function that is not declared in scope.

The function may be misspelled, declared in a module this file does not
import, or private to another module. A function from a standard-library
module is called through the module's name after importing it, such as
`math.sqrt(x)` after `import std.math;`.

## Example

```hew,compile_fail
fn greet(name: string) {
    println(f"hello, {name}");
}

fn main() {
    gret("Ada");
}
```

## How to fix

Call the function by its declared name, and import the module that declares
it when it lives elsewhere.

```hew
fn greet(name: string) {
    println(f"hello, {name}");
}

fn main() {
    greet("Ada");
}
```
