# E_ORPHAN_IMPL

A trait was implemented for a type when neither the trait nor the type
belongs to this package.

An `impl Trait for Type` must live in the package that declares the trait or
the one that declares the type. Otherwise two packages could each provide
their own implementation, and a program that used both would have two
conflicting answers.

## Example

```hew,compile_fail
impl Eq for Vec<i64> {
    fn eq(self, other: Vec<i64>) -> bool { true }
}

fn main() {}
```

## How to fix

Wrap the foreign type in a type of your own and implement the trait for that.

```hew
type Scores { values: Vec<i64>; }

trait Total { fn total(self) -> i64; }

impl Total for Scores {
    fn total(self) -> i64 {
        var sum = 0;
        for value in self.values { sum = sum + value; }
        sum
    }
}

fn main() {
    println(Scores { values: [1, 2, 3] }.total());
}
```
