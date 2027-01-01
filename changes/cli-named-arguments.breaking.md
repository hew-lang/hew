### Source changes

#### Standard library API

**`cli.ValueKind` has two more variants.** `Required` and `Optional` are the
kinds of a command's named positional arguments. Add arms for them, or a `_`
arm, to a `match` that lists every kind:

```hew
match argument.kind {
    .Flag => "flag",
    .Required => "positional",
    .Optional => "positional",
    _ => "option",
}
```
