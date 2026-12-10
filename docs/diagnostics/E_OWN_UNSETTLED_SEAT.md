# E_OWN_UNSETTLED_SEAT

An actor state field may be left empty if a step fails or the handler suspends.

Actor state outlives each message. When a handler moves a state field out and
refills it later, the field is empty in between. If a step in that window can
fail, suspend or exit the handler, the actor could keep running with an empty
field, so the compiler refuses it.

## Example

```hew,compile_fail
#[resource]
type Seat { number: i64; }
impl Seat { fn close(consume self) { println(f"close {self.number}"); } }

fn take(consume seat: Seat) -> i64 { seat.number }

actor Booth {
    var seat: Seat;

    receive fn swap(next: i64) -> i64 {
        defer println(f"now {seat.number}");
        defer { seat = Seat { number: 100 / next }; }
        take(seat)
    }
}

fn main() {
    let booth = spawn Booth { seat: Seat { number: 1 } };
    println(booth.swap(2).expect("swap"));
}
```

## How to fix

Build the replacement first, then move the old value out and assign the
replacement in consecutive steps that cannot fail.

```hew
#[resource]
type Seat { number: i64; }
impl Seat { fn close(consume self) { println(f"close {self.number}"); } }

fn take(consume seat: Seat) -> i64 { seat.number }

actor Booth {
    var seat: Seat;

    receive fn swap(next: i64) -> i64 {
        let replacement = Seat { number: 100 / next };
        let old = seat;
        seat = replacement;
        take(old)
    }
}

fn main() {
    let booth = spawn Booth { seat: Seat { number: 1 } };
    println(booth.swap(2).expect("swap"));
    stop(booth);
    stopped(booth);
}
```
