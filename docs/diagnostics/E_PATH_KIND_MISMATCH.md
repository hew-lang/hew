# E_PATH_KIND_MISMATCH

An enum variant was built or matched with the wrong form.

A variant is written the way it is declared. A record variant such as `Circle {
radius: i64; }` uses braces with field names; a tuple variant such as
`Square(i64)` uses parentheses; a unit variant takes neither.

## Example

```hew,compile_fail
enum Shape {
    Circle { radius: i64; }
    Square(i64);
}

fn main() {
    let s = Shape.Circle(3);
}
```

## How to fix

Use the form of the variant's declaration. Supply every field of a record
variant directly. To reuse fields from an existing variant, match it first
and bind the fields you need. When the surrounding expression supplies
the enum type, omit type arguments on the variant.

```hew
enum Shape {
    Circle { radius: i64; }
    Square(i64);
}

fn main() {
    let shapes = [Shape.Circle { radius: 3 }, Shape.Square(2)];
    for s in shapes {
        match s {
            .Circle { radius } => println(radius),
            .Square(side) => println(side),
        }
    }
}
```
