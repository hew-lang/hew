# E_MACRO_BODY_PLACEMENT

An attribute macro placed `$f.body` somewhere it cannot go.

`$f.body` is the original function's body. Its `return`, `?` and `return error`
must still leave the function, so the body is placed directly in a function the
template writes, as the body or as a statement or tail of it, at most once.
Inside a loop, closure or nested block, those jumps would mean something else.

## Example

```hew,compile_fail
macro retried {
    #[()] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where {
            for _ in 0..3 {
                $f.body
            }
        }
    }
}

fn main() {}
```

## How to fix

Place `$f.body` directly in the generated function. Put repeated work in a
helper that the template writes, and call it before or after the body.

```hew
macro retried {
    #[()] $f:fn => items {
        fn attempt() -> bool {
            true
        }

        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where {
            for _ in 0..3 {
                if attempt() { break; }
            }
            $f.body
        }
    }
}

#[retried]
fn connect() -> i64 { 1 }

fn main() {
    println(connect());
}
```
