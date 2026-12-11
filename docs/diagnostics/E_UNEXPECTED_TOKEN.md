# E_UNEXPECTED_TOKEN

The parser found one token where the grammar requires another.

The message names what was required and what was found. A missing `;`,
`,`, `)` or `}` on the line before the reported position is the most common
cause: the parser only notices when it reaches the next token.

## Example

```hew,compile_fail
fn main() {
    let count = 1
    println(count);
}
```

## How to fix

Insert the token the message asks for, usually at the end of the previous
line.

```hew
fn main() {
    let count = 1;
    println(count);
}
```
