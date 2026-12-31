# E_DUPLICATE_HOOK

An actor or supervisor declares a hook more than once.

An actor can have only one start hook, one crash hook and one down hook. Each actor
or supervisor can also have only one interceptor.

## Example

```hew,compile_fail
actor Worker {
    #[on(start)]
    fn prepare() { println("preparing"); }

    #[on(start)]
    fn announce() { println("ready"); }
}

fn main() {}
```

## How to fix

Keep one attribute and combine the work in a single method. For an
interceptor, pass the call on or refuse it exactly once.

```hew
actor Worker {
    #[on(start)]
    fn prepare() {
        println("preparing");
        println("ready");
    }
}

fn main() {}
```
