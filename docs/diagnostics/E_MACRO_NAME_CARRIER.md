# E_MACRO_NAME_CARRIER

An attribute macro does not produce exactly one function with the original
name.

An attribute macro replaces the function it decorates. Callers and other
attributes, such as `#[test]`, still refer to the original name, so the
template must produce exactly one function named `$f.name`.

## Example

```hew,compile_fail
macro renamed {
    #[()] $f:fn => items {
        fn wrapper() -> i64 { 1 }
    }
}

fn main() {}
```

## How to fix

Produce one function named `$f.name`. Other generated items may use other
names.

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
