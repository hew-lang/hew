# E_EVERY_SIGNATURE

A periodic receive function takes arguments, returns a value or generates a stream.

The timer sends a tick with no payload. It has no caller waiting for a
reply or consuming a stream.

## Example

```hew,compile_fail
actor Clock {
    #[every(1s)]
    receive fn tick(n: i64) {}
}

fn main() {}
```

## How to fix

Use a plain `receive fn` with no parameters or return annotation. Keep
any state the timer needs in the actor.

```hew
actor Clock {
    #[every(1s)]
    receive fn tick() {}
}

fn main() {}
```
