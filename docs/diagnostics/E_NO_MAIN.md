# E_NO_MAIN

The file has no `fn main`, so it cannot be built or run as a program.

`hew build` and `hew run` start a program at `fn main`. A file without one is a
library: check it with `hew check` and run its tests with `hew test`.

## How to fix

Add `fn main`, or use `hew check` and `hew test` for a library.

```hew
fn main() {
    println("hello");
}
```
