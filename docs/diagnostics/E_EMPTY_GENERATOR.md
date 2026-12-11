# E_EMPTY_GENERATOR

A `gen { }` block never yields, so the type of its values cannot be known.

A generator block's element type comes from its `yield` expressions. With
none, nothing says what it produces.

## Example

```hew,compile_fail
fn main() {
    let numbers = gen { };
}
```

## How to fix

Yield at least one value in the block.

```hew
fn main() {
    let numbers = gen {
        yield 1;
        yield 2;
    };
    for value in numbers {
        println(value);
    }
}
```
