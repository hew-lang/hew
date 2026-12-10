# E_ATTRIBUTE_MACRO_POSITION

An attribute macro was applied to something it cannot rewrite.

An attribute macro rewrites a function: it receives the function's name,
parameters and body and produces new functions. It cannot be placed on a type,
a field or a function declaration that has no body, and a macro used on a
member must produce functions.

## Example

```hew,compile_fail
macro traced {
    #[()] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where { println("enter"); $f.body }
    }
}

#[traced]
type Point { x: i64; }

fn main() {}
```

## How to fix

Apply the macro to a function with a body.

```hew
macro traced {
    #[()] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where { println("enter"); $f.body }
    }
}

#[traced]
fn greet() { println("hello"); }

fn main() { greet(); }
```
