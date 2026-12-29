### Source changes

#### Standard library API

**`math.clamp` returns the value, not a `Result`.** It takes any ordered type
instead of `i64` alone. Remove the `?`, `handle` or `expect` that followed it.
Bounds that may be reversed need a check before the call, because
`math.clamp` now panics on them. `math.MathError` is removed.

```hew
import std.math;

fn main() {
    println(math.clamp(12, 0, 10)); // was: math.clamp(12, 0, 10)?
    println(math.clamp(1.5, 0.0, 1.0));
}
```
