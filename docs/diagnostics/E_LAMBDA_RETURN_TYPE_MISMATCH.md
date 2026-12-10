# E_LAMBDA_RETURN_TYPE_MISMATCH

A lambda actor's body returns a different type than its declared reply type.

In `actor |n: i64| -> i64 { ... }`, `-> i64` is the reply type. The value of
the body is sent back as the reply, so it must have that type.

## Example

```hew,compile_fail
fn main() {
    let doubler = actor |n: i64| -> i64 {
        "two"
    };
}
```

## How to fix

Make the body produce the reply type, or change the declared reply type.

```hew
fn main() {
    let doubler = actor |n: i64| -> i64 {
        n * 2
    };
    println(doubler(21).expect("reply"));
}
```
