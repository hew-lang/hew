# E_MODULE_USED_AS_VALUE

A module name was used where a value is expected.

After `import std.math;`, `math` names the module so that you can reach its
items, such as `math.abs`. A module is not a value: it cannot be stored, passed
or returned.

## Example

```hew,compile_fail
import std.math;

fn main() {
    let m = math;
}
```

## How to fix

Use an item of the module instead of the module itself.

```hew
import std.math;

fn main() {
    println(math.abs(-3));
}
```
