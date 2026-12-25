# E_RESULT_DROPPED

A `Result` was ignored, so its error would be lost.

A call that returns `Result` can fail. Using it as a statement and ignoring the
value would hide the failure, so every `Result` must be handled. Bare actor calls
return `Result<T, ActorError<E>>` because the actor can stop or refuse
a request. Only rejected policy calls and mailbox submissions return
a sealed request for retry.

The same goes for a `Result` that ends a loop body or a branch of an `if` or
`match` statement, as in `if ready { save("notes") }`: nothing uses the
branch's value. A deferred call such as `defer save("notes");` drops its result
too. Handle the failure inside the action, as in
`defer { save("notes") handle e { println(e); } }`.

It also goes for a forked call that can fail, as in `fork save("notes");`:
nothing awaits the task, so nothing learns of the failure. Keep the task and
`await` it. A forked call of an actor's handler that declares no failure needs
nothing, because the runtime reports an actor that crashes.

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
