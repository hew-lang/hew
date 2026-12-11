# E_EXTERN_RT_SYMBOL

An `extern "rt"` block declares a runtime function that is not part of the
runtime's stable interface.

`extern "rt"` calls directly into the Hew runtime. Only functions the runtime
publishes as stable may be named there; the others manage the scheduler and
actor lifecycle and calling them from a program would break it.

## Example

```hew,compile_fail
extern "rt" {
    fn hew_sched_init();
}

fn main() {}
```

## How to fix

Use the standard-library API that wraps the behaviour you need, or declare
only stable runtime functions.
