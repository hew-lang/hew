# E_INTERCEPT_SIGNATURE

An interceptor has the wrong signature.

An interceptor takes one `Call` and returns the matching `Outcome`. The
actor type ties the two together. A lifecycle hook has a different role
and needs its own method.

## Example

```hew,compile_fail
actor Worker {
    #[intercept]
    fn guard() {}

    receive fn run() {}
}

fn main() {}
```

## How to fix

On an actor, use `Self` for both types and declare no type parameters.
A supervisor intercepts calls to different children, so its method takes
one type parameter, as in `fn guard<A>(call: Call<A>) -> Outcome<A>`.

```hew
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        call.proceed()
    }

    receive fn run() {}
}

fn main() {}
```
