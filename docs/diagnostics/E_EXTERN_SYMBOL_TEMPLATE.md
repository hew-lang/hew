# E_EXTERN_SYMBOL_TEMPLATE

An `#[extern_symbol(...)]` attribute has a malformed symbol template.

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

Give a single, well-formed template string, or leave the attribute off when
the foreign name is the same as the declared one.
