# E_TYPE_MISMATCH

A value has a different type from the one its position requires.

Every place that takes a value has a type: a `let` with an annotation, a
function parameter, a field, a pattern. Hew does not convert between types
implicitly, so an `i32` is not accepted where an `i64` is expected, and a
`string` is not accepted where an integer is. The message names the type that
was expected and the type that was found.

## Example

```hew,compile_fail
fn double(value: i64) -> i64 {
    value * 2
}

fn main() {
    println(double("4"));
}
```

## How to fix

Pass a value of the expected type, converting it explicitly where a conversion
exists, such as `as i64` between numbers or `parse` for text.

```hew
fn double(value: i64) -> i64 {
    value * 2
}

fn main() {
    let small: i32 = 4;
    println(double(small as i64));
}
```

A call on a bare actor handle returns `Result<R, ActorError<E>>`.
For an infallible handler, write `ActorError` or infer the type.
A call through `policy(target, on_full: .Reject)` can return a sealed
request on refusal. Use `ActorError<E, _>` to infer that request type.

```hew
actor Counter {
    receive fn bump() -> i64 {
        1
    }
}

fn main() {
    let counter = spawn Counter;
    let result: Result<i64, ActorError> = counter.bump();
    println(result.expect("counter replies"));
    stop(counter);
}
```
