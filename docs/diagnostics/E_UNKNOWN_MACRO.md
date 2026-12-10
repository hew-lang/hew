# E_UNKNOWN_MACRO

A macro call names a macro that is not defined.

A call such as `name!(...)` must name a built-in macro, such as `include_str!`,
or a macro declared or imported in this module.

## Example

```hew,compile_fail
fn main() {
    let text = include_text!("notes.txt");
}
```

## How to fix

Fix the name, or import the macro. To read a file at compile time, use
`include_str!` or `include_bytes!`:

```hew,ignore
let text = include_str!("notes.txt");
```
