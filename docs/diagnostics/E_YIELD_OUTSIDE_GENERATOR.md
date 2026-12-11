# E_YIELD_OUTSIDE_GENERATOR

`yield` was used outside a generator.

`yield` hands a value to whoever is iterating a generator, so it only makes
sense inside a `gen fn` or a `gen { }` block.

## Example

```hew,compile_fail
fn numbers() -> i64 {
    yield 1;
    2
}

fn main() {
    println(numbers());
}
```

## How to fix

Declare the function with `gen fn`, giving the type of the values it yields,
and iterate it.

```hew
gen fn numbers() -> i64 {
    yield 1;
    yield 2;
}

fn main() {
    for value in numbers() {
        println(value);
    }
}
```
