# E_LIMIT_VEC_ELEMENT

The compiler cannot index or slice a vector of this element type.

The element type can be valid in a function signature even when the compiler
cannot read it out of a vector. For example, a unit value has no stored data.

## Example

```hew,compile_fail
fn first(xs: Vec<()>) {
    xs[0]
}

fn main() {}
```

## How to fix

If you only need the number of entries, use a count. If each entry records
whether a step finished, store that information in a Boolean.

```hew
fn first(xs: Vec<bool>) -> bool {
    xs[0]
}

fn main() {
    println(first([true, false]));
}
```
