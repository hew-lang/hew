# E_CONTEXT_READER_OUTSIDE_HANDLER

A context reader such as `@actor_id` was used outside an actor's handler.

`@actor_id`, `@supervisor` and `@trace_span` describe the actor that is
handling the current message. They are available directly in the body of a
`receive fn`, and not in ordinary functions, closures or `main`, which run
without that context.

## Example

```hew,compile_fail
fn main() {
    println(@actor_id);
}
```

## How to fix

Read the context in the handler, and pass the value on to any helper that
needs it.

```hew
actor Worker {
    receive fn report() -> bool {
        let id = @actor_id;
        id == id
    }
}

fn main() {
    let worker = spawn Worker;
    println(worker.report().expect("report"));
}
```
