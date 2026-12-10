# E_SUPERVISOR_POOL_OF_SUPERVISORS

A supervisor `pool` contains supervisors.

A pool holds identical worker actors. Supervisors are arranged as named
children instead.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Team {
    strategy: one_for_one;
    child lead: Worker { id: 1 };
}

supervisor Farm {
    strategy: simple_one_for_one;
    pool teams: Team count: 3;
}

fn main() {}
```

## How to fix

Make the pool hold actors, or declare each nested supervisor as a `child`.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Team {
    strategy: one_for_one;
    child lead: Worker { id: 1 };
}

supervisor Service {
    strategy: one_for_one;
    child team: Team;
    child spare: Worker { id: 2 };
}

fn main() {
    let service = spawn Service;
    println(service.spare.work(10).expect("work"));
}
```
