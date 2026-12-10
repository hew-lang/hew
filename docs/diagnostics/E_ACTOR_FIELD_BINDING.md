# E_ACTOR_FIELD_BINDING

An actor's state field was declared without `let` or `var`.

Actor state is declared like local bindings: `let` for a field that never
changes after the actor starts and `var` for one its handlers update.

## Example

```hew,compile_fail
actor Counter {
    count: i64;
    receive fn add(n: i64) { count = count + n; }
}

fn main() {}
```

## How to fix

Start the field with `var` if handlers change it, or `let` if they only read
it.

```hew
actor Counter {
    var count: i64;
    receive fn add(n: i64) -> i64 {
        count = count + n;
        count
    }
}

fn main() {
    let counter = spawn Counter { count: 0 };
    println(counter.add(2).expect("add"));
    stop(counter);
    stopped(counter);
}
```
