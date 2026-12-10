# E_MEMBER_TERMINATOR

A field or member declaration is missing its closing `;`.

Members of a `type`, `actor`, `trait` or `machine` body each end with `;`.

## Example

```hew,compile_fail
type Point { x: i64 y: i64; }

fn main() {}
```

## How to fix

End each member with `;`.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let p = Point { x: 1, y: 2 };
    println(p.x + p.y);
}
```
