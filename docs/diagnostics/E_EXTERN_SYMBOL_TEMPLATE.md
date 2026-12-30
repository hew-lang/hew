# E_EXTERN_SYMBOL_TEMPLATE

An `#[extern_symbol(...)]` template is malformed or cannot expand for this receiver.

The attribute takes exactly one string: the foreign symbol name, with `{...}`
placeholders that the compiler fills in. Every `{` must be closed by `}`.

## Example

```hew,compile_fail
extern "C" {
    #[extern_symbol("{oops")]
    fn abs(value: i32) -> i32;
}

fn main() {}
```

## How to fix

Use a fixed symbol name without placeholders for a receiver that
does not support substitution. Otherwise give a single, well-formed
template string or leave the attribute off when
the foreign name is the same as the declared one.

```hew
extern "C" {
    fn abs(value: i32) -> i32;
}

fn main() {}
```
