# E_NOWAIT_SUSPENDS

A `#[nowait]` function, or a callback that must not wait, may suspend.

A `#[nowait]` function promises that neither its body nor anything it calls
waits. A callback has the same limit where it fills an `fn[nowait]` parameter,
or is stored under a function type that does not say `fn[suspends]`. The error
names the call that can wait.

## Example

```hew,compile_fail
#[nowait]
fn sample() -> i64 {
    sleep(1ms);
    1
}

fn main() {
    println(sample());
}
```

## How to fix

Do the waiting in the caller and pass in the result, or drop `#[nowait]` if the
function has to wait. For a stored callback that may wait, write its type as
`fn[suspends]`.
