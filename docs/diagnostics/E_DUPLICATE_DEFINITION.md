# E_DUPLICATE_DEFINITION

The same name is declared twice where only one declaration is allowed.

Two items in one module, two methods for one type, two parameters of one
closure, or two bindings in the same block cannot share a name: every later
use would be ambiguous. A binding in an inner block may reuse an outer name;
only the same scope is refused.

## Example

```hew,compile_fail
fn main() {
    let size = 4;
    let size = 8;
    println(size);
}
```

## How to fix

Give the second declaration its own name, or assign to the first one if it
was meant to change.

```hew
fn main() {
    var size = 4;
    size = 8;
    println(size);
}
```
