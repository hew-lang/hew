# E_SEPARATOR_AFTER_BODY

A `,` or `;` follows a block that already ends its member or arm.

A member such as a `receive fn`, or a `match` arm whose body is a block, ends
at its closing `}`. A separator after it is left over.

## Example

```hew,compile_fail
actor Logger {
    receive fn log(line: string) { println(line); },
}

fn main() {}
```

## How to fix

Remove the separator.

```hew
actor Logger {
    receive fn log(line: string) { println(line); }
}

fn main() {}
```
