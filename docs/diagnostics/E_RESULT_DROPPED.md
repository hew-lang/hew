# E_RESULT_DROPPED

A `Result` was ignored, so its error would be lost.

A call that returns `Result` can fail. Using it as a statement and ignoring the
value would hide the failure, so every `Result` must be handled. Actor sends
return `Result<T, ActorError>` too, because the actor may have stopped.

## Example

```hew,compile_fail
fn save(text: string) -> Result<(), string> {
    if text.is_empty() { .Err("nothing to save") } else { .Ok(()) }
}

fn main() {
    save("notes");
}
```

## How to fix

Handle the result with `match`, `?` or `handle`, call `.expect("...")` to stop
the program on failure, or discard it on purpose with `let _ = ...;`.

```hew
fn save(text: string) -> Result<(), string> {
    if text.is_empty() { .Err("nothing to save") } else { .Ok(()) }
}

fn main() {
    match save("notes") {
        .Ok(()) => println("saved"),
        .Err(e) => println(f"failed: {e}"),
    }
    save("draft").expect("save draft");
    let _ = save("");
}
```
