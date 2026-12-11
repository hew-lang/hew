# E_RETURN_TYPE_MISMATCH

A bare `return` leaves a function that must produce a value.

`return;` with no value ends a function that returns nothing. In a function
declared with `-> T`, every `return` must carry a value of type `T`.

## Example

```hew,compile_fail
fn first_even(values: Vec<i64>) -> i64 {
    for value in values {
        if value % 2 == 0 {
            return value;
        }
    }
    return;
}

fn main() {
    println(first_even([1, 4, 5]));
}
```

## How to fix

Return a value of the declared type on every path, or return an `Option`
when there may be nothing to give back.

```hew
fn first_even(values: Vec<i64>) -> Option<i64> {
    for value in values {
        if value % 2 == 0 {
            return .Some(value);
        }
    }
    return .None;
}

fn main() {
    match first_even([1, 4, 5]) {
        .Some(value) => println(value),
        .None => println("no even value"),
    }
}
```
