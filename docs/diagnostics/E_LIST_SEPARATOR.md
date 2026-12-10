# E_LIST_SEPARATOR

Items of a list are not separated by commas.

Arguments, array elements, `match` arms and other lists separate their items
with `,`. A `;` ends a declaration or statement, not a list item.

## Example

```hew,compile_fail
fn main() {
    let n = 1;
    let word = match n { 0 => "zero" _ => "other" };
    println(word);
}
```

## How to fix

Add the missing comma.

```hew
fn main() {
    let n = 1;
    let word = match n { 0 => "zero", _ => "other" };
    println(word);
}
```
