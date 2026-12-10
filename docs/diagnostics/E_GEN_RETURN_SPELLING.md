# E_GEN_RETURN_SPELLING

A `gen fn` declares `Generator<Y, R>` as its return type.

The return type of a `gen fn` is the type of the values it yields. Calling the
function produces the generator; the signature does not spell it.

## Example

```hew,compile_fail
gen fn counter() -> Generator<i64, ()> {
    yield 1;
    yield 2;
}

fn main() {}
```

## How to fix

Write the yielded type after `->`.

```hew
gen fn counter() -> i64 {
    yield 1;
    yield 2;
}

fn main() {
    for n in counter() {
        println(n);
    }
}
```
