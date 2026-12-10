# E_MACRO_BAD_PROJECTION

An attribute macro used a projection of `$f` that does not exist.

A function capture `$f` offers the projections `.vis`, `.name`, `.generics`,
`.params`, `.args`, `.ret`, `.where` and `.body`; a `$m:method` capture also
offers `.receiver`. Attribute arguments are separate captures, such as
`$label`.

## Example

```hew,compile_fail
macro logged {
    #[($label:literal)] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where {
            println($f.label);
            $f.body
        }
    }
}

#[logged("answer")]
fn answer() -> i64 { return 42; }

fn main() {}
```

## How to fix

Use one of the projections, or a capture from the attribute's argument pattern.

```hew
macro logged {
    #[($label:literal)] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where {
            println($label);
            $f.body
        }
    }
}

#[logged("answer")]
fn answer() -> i64 { return 42; }

fn main() {
    println(answer());
}
```
