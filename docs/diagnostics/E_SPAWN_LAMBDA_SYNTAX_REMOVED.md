# E_SPAWN_LAMBDA_SYNTAX_REMOVED

A lambda actor used the removed `spawn (...) => ...` form.

A lambda actor is written `actor |params| { body }`, and `spawn` starts it.

## Example

```hew,compile_fail
fn main() {
    let echo = spawn (msg: string) => println(msg);
}
```

## How to fix

Use the `actor` form. The [actors guide](https://docs.hew.sh/language.actors)
covers lambda actors in full.
