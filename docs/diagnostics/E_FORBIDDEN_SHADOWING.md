# E_FORBIDDEN_SHADOWING

A local binding reuses the name of an actor field or a module constant.

Inside an actor, a bare name such as `count` reads the actor's field. A
parameter or local with the same name would make every later `count` mean
something else, so it is refused. The same applies to a module constant.
Shadowing an ordinary local in an inner block is only a warning.

## Example

```hew,compile_fail
actor Counter {
    var count: i64 = 0;
    receive fn add(count: i64) {}
}

fn main() {}
```

## How to fix

Give the parameter or local its own name.

```hew
actor Counter {
    var count: i64 = 0;
    receive fn add(amount: i64) -> i64 {
        count = count + amount;
        count
    }
}

fn main() {
    let counter = spawn Counter;
    println(counter.add(2).expect("add"));
}
```
