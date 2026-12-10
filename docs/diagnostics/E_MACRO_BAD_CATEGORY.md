# E_MACRO_BAD_CATEGORY

An attribute macro rule produces something other than items.

An attribute rule (`#[(...)] $f:fn => ...`) replaces the function it is
attached to, so it must produce declarations: `=> items { ... }`.

## Example

```hew,compile_fail
macro logged {
    #[($label:literal)] $f:fn => expr {
        println($label)
    }
}

fn main() {}
```

## How to fix

Write the rule as `=> items` and produce the function again.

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
