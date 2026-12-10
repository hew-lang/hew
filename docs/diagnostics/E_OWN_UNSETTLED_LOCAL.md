# E_OWN_UNSETTLED_LOCAL

A local variable may be empty where it is read, because a step that refills it
can fail.

When a value is moved out of a `var` and a later step puts a new value back,
there is a window in which the variable is empty. If a step in that window can
fail, code that runs after the failure, such as a `defer`, could find the
variable empty or full, so the compiler refuses the read.

## Example

```hew,compile_fail
#[resource]
type Seat { number: i64; }
impl Seat { fn close(consume self) { println(f"close {self.number}"); } }

fn take(consume seat: Seat) -> i64 { seat.number }

fn run(next: i64) -> i64 {
    var seat = Seat { number: 1 };
    defer println(f"last sees {seat.number}");
    defer { seat = Seat { number: 100 / next }; }
    take(seat)
}

fn main() { println(run(2)); }
```

## How to fix

Prepare the replacement before the variable becomes empty, then swap it in
straight away, or read the variable before the step that empties it.

```hew
#[resource]
type Seat { number: i64; }
impl Seat { fn close(consume self) { println(f"close {self.number}"); } }

fn take(consume seat: Seat) -> i64 { seat.number }

fn run(next: i64) -> i64 {
    var seat = Seat { number: 1 };
    let replacement = Seat { number: 100 / next };
    let old = seat;
    seat = replacement;
    defer println(f"last sees {seat.number}");
    take(old)
}

fn main() { println(run(2)); }
```
