### Source changes

#### Language

**A branch may not drop a value.** An `if`, `if let` or `match` used as a
statement reports each branch that ends in a value nothing uses. Discard it with
`;`, or bind the whole expression:

```hew
fn log(line: string) -> i64 {
    println(line);
    line.len()
}

fn main() {
    let verbose = true;
    if verbose {
        log("ready");
    }
}
```

**Unsendable messages are refused where the handler is declared.** A
`receive fn` with a parameter or reply that holds an `Rc` or `Weak` could be
declared as long as nothing called it. Send the value it holds instead, or keep
it in one actor's state.

**One crash hook.** An actor with two `#[on(crash)]` hooks was accepted.
Combine the bodies.

**A function that returns `Never` may not return.** End its body with `panic`,
`exit`, an endless `loop` or a call of another such function, or change its
return type.

**Attributes on imports and macros.** An attribute the compiler does not know
was ignored in front of an `import` or a `macro`. Remove it.

**Macro patterns.** A capture's follow token is now checked through repetitions,
so `($($value:expr)*)` and `($($kind:ty),* $name:ident)` are refused. Add a
separator: `($($value:expr),*)`, `($($kind:ty),* ; $name:ident)`.

**`value is TypeName` is removed.** It never tested anything, because a value's
type is known. Remove the test, or use `match` to tell an enum's variants apart.
Rust clients should remove matches on `TypeErrorKind::RedundantIs`.
