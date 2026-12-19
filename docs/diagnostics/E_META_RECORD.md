# E_META_RECORD

A record literal in a bare `with` binding needs parentheses.

In a bare list of metadata bindings, the next opening brace starts the
body of the `with` expression.

## Example

```hew,compile_fail
#[wire]
type Label {
    text: string @1;
}

const L: MetaKey<Label> = MetaKey.new();

fn main() {
    with L: Label { text: "b" } { println("request"); };
}
```

## How to fix

Parenthesize the record literal or the entire binding list.

```hew
#[wire]
type Label {
    text: string @1;
}

const L: MetaKey<Label> = MetaKey.new();

fn main() {
    with L: (Label { text: "b" }) { println("request"); };
    with (L: Label { text: "b" }) { println("request"); };
}
```
