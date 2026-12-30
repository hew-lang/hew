# E_DIRECT_CALL_REQUIRED

An operation that requires a direct call was used as a function value.

`shutdown` uses the labels at each call to decide how to shut down.
A compiler codec likewise needs the type at the call, and a variadic
foreign function needs the list of arguments. An actor method needs its
actor context, and a consuming method needs an explicit receiver.

## Example

```hew,compile_fail
fn main() {
    let finish = shutdown;
    finish();
}
```

## How to fix

Call the operation directly. If you need a function value, put the call
in a closure with the arguments it needs.

```hew
fn main() {
    let finish = || shutdown(within: 5s);
    finish();
}
```
