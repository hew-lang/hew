# E_SELECT_BORROW

A `select` source uses a value already borrowed by another source.

Hew prepares the sources before it chooses an arm. A call that can change
its receiver needs exclusive access until selection and cleanup finish.
Even the expression that computes a timeout runs while that borrow is active.

## Example

```hew,compile_fail
type Job { text: string; }

impl Job {
    fn work(var self) -> i64 {
        self.text = "done";
        1
    }
}

fn main() {
    var job = Job { text: "ready" };
    let answer = select {
        n from job.work() => n,
        after { println(job.text); 1ms } => 0,
    };
    println(answer);
}
```

## How to fix

Read the value before the selection or use an independent value for the other source.

```hew
type Job { text: string; }

impl Job {
    fn work(var self) -> i64 {
        self.text = "done";
        1
    }
}

fn main() {
    var job = Job { text: "ready" };
    println(job.text);
    let answer = select {
        n from job.work() => n,
        after 1ms => 0,
    };
    println(answer);
}
```
